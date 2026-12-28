# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural/flange_analysis module report (#7990) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no finite-element or licensed solver is run.
"""
from contextlib import contextmanager
from copy import deepcopy
import html
import os
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/structural/flange_analysis"
SPEC = kit.ReportSpec(
    slug="flange_analysis",
    title="Flange analysis module analysis",
    subtitle="ASME VIII-1 Appendix 2 integral flange rating on the PVEng (2008) example",
    package=PACKAGE,
    reviewed_revision="6e933119c18db4719451f29476911795ead7cbc6",
    builder="scripts/reports/build_flange_analysis_module_report.py",
    report_test="tests/reporting/test_flange_analysis_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "calculations", "factors", "render", "workflow")]
            + ["tests/structural/test_flange_analysis.py",
               "tests/structural/test_flange_analysis_inputs_7990.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7990: API inventory, the PVEng (2008) integral flange worked "
              "by hand (gasket width, bolt loads, moments) and against the published stresses, the "
              "bolt-spacing correction, a pressure sweep and the tapered-to-uniform hub limit; fix F1 "
              "(boolean temperature, oversized integers and non-mapping input refused with ValueError) "
              "and open findings F2 to F4."}, {
    "revision": "B", "date": "2026-12-26",
    "change": "Corrects the operating load comparison and protects existing workflow outputs (F3).",
}],
    readme_intro=("inventories the public API of\n"
                  "`src/digitalmodel/structural/flange_analysis`, works the PVEng (2008) integral\n"
                  "flange by hand and against its published values, and records fixes F1 and F3 and open\n"
                  "findings F2 and F4. Material qualification, leakage and physical validation are\n"
                  "`NOT_EVALUATED`."),
)
CASE = {  # PVEng, Loads on Flanges - The ASME Way (2008), pp. 12-14 (as pinned in the package tests).
    "flange_type": "integral", "units": "US_customary",
    "geometry": {"A": 22.0, "B": 16.0, "C": 20.25, "t": 1.75, "g0": 0.75, "g1": 0.75, "h": 0.375},
    "bolts": {"count": 16, "diameter": 1.0, "root_area": 0.566, "Sa": 20000.0, "Sb": 20000.0},
    "gasket": {"m": 3.0, "y": 10000.0, "b0": 0.375, "outer_diameter": 17.75, "inner_diameter": 16.25},
    "design": {"P": 100.0, "temperature_F": None, "Sf_operating": 20000.0, "Sf_seating": 20000.0,
               "Sn_operating": 20000.0, "Sn_seating": 20000.0, "hub_stress_multiplier": 1.5,
               "E_operating": 27900000.0, "E_seating": 27900000.0,
               "apply_bolt_spacing_correction": False},
}
PUBLISHED = {  # PVEng (2008), pp. 12-14, as pinned in tests/structural/test_flange_analysis.py
    "Wm1": 32941.0, "Wm2": 164849.0, "Am": 8.242, "Ab": 9.056,
    "T": 1.765, "U": 6.877, "Y": 6.258, "Z": 3.246,
    "M_operating": 55998.0, "M_seating": 269196.0,
    "operating": {"S_H": 5945.0, "S_R": 1759.0, "S_T": 1444.0, "J": 0.094},
    "seating": {"S_H": 28577.0, "S_R": 8454.0, "S_T": 6943.0, "J": 0.452},
}
PRESSURES_PSI = [100.0, 300.0, 500.0, 550.0, 600.0]
TAPER_RATIOS = [1.001, 1.00001, 1.0000001]
INPUTS = {"case": CASE, "published": PUBLISHED, "pressures_psi": PRESSURES_PSI, "taper_ratios": TAPER_RATIOS}


@contextmanager
def _tracked_wiki():
    """Resolve citations against the tracked metadata-only stubs, then restore the environment."""
    previous = os.environ.get("LLM_WIKI_PATH")
    os.environ["LLM_WIKI_PATH"] = str(kit.ROOT)
    try:
        yield
    finally:
        if previous is None:
            os.environ.pop("LLM_WIKI_PATH", None)
        else:
            os.environ["LLM_WIKI_PATH"] = previous


def _refused(call):
    try:
        call()
    except ValueError as exc:
        return str(exc)
    except Exception as exc:  # noqa: BLE001 - recorded, not hidden
        return f"{type(exc).__name__}: {exc}"
    return "accepted"


def calculate(scratch):
    """Run the public functions on the published case."""
    kit.check_scratch(scratch)
    import math

    from digitalmodel.structural.flange_analysis.calculations import analyze
    from digitalmodel.structural.flange_analysis.factors import hub_factors

    def variant(**design):
        case = deepcopy(CASE)
        case["design"].update(design)
        return case

    with _tracked_wiki():
        base = analyze(deepcopy(CASE))
        spaced = analyze(variant(apply_bolt_spacing_correction=True))
        sweep = {f"{p:g}": analyze(variant(P=p)) for p in PRESSURES_PSI}
        refusals = {
            "temperature_F = true": _refused(lambda: analyze(variant(temperature_F=True))),
            "P = 10**400": _refused(lambda: analyze(variant(P=10**400))),
            "settings = []": _refused(lambda: analyze([])),
            "bolts.count = 2": _refused(lambda: analyze(dict(deepcopy(CASE), bolts=dict(CASE["bolts"], count=2)))),
            "hub_stress_multiplier = 2.0": _refused(lambda: analyze(variant(hub_stress_multiplier=2.0))),
        }
    h0 = math.sqrt(CASE["geometry"]["B"] * CASE["geometry"]["g0"])
    g0 = CASE["geometry"]["g0"]
    taper = {f"{r:.7f}": hub_factors(g0=g0, g1=g0 * r, h=CASE["geometry"]["h"], h0=h0) for r in TAPER_RATIOS}
    keep = ("T", "U", "Y", "Z", "F", "V", "f", "h0", "e", "d", "L", "Bsc")
    return kit.canonical({
        "inputs": INPUTS,
        "gasket": base["gasket"],
        "bolt_loads": base["bolt_loads"],
        "component_loads": base["component_loads"],
        "moment_arms": base["moment_arms"],
        "moments": base["moments"],
        "factors": {k: base["factors"][k] for k in keep},
        "conditions": base["conditions"],
        "governing": {"check": base["governing_check"], "utilization": base["governing_utilization"],
                      "status": base["screening_status"], "n_checks": len(base["checks"])},
        "bolt_spacing": {"seating_S_H": spaced["conditions"]["seating"]["S_H"],
                         "governing_utilization": spaced["governing_utilization"],
                         "status": spaced["screening_status"]},
        "sweep": {p: {"governing_check": r["governing_check"], "utilization": r["governing_utilization"],
                      "status": r["screening_status"]} for p, r in sweep.items()},
        "taper_limit": taper,
        "refusals": refusals,
    })


def _pct(ours, published):
    return f"{100 * (ours / published - 1):+.3f} %"


def sections(data):
    """Render the canonical PVEng case with finite, positive numerical results."""
    from digitalmodel.common import validate

    # These fields are required even if a whole column is absent from the results.
    for group, fields in (
        ("bolt_loads", ("H", "Hp", "Wm1", "Wm2", "Am", "Ab", "W_seating")),
        ("component_loads", ("HD", "HT", "HG")),
        ("moments", ("operating", "seating")),
        ("moment_arms", ("hG", "hT")),
        ("gasket", ("b", "G")),
        ("factors", ("T", "U", "Y", "Z", "Bsc")),
        ("governing", ("utilization", "n_checks")),
        ("bolt_spacing", ("seating_S_H", "governing_utilization")),
    ):
        for field in fields:
            validate.positive(f"{group}.{field}", data[group].get(field))
    for condition in ("operating", "seating"):
        for field in ("S_H", "S_R", "S_T", "J"):
            validate.positive(f"{condition}.{field}", data["conditions"][condition].get(field))
    for pressure, row in data["sweep"].items():
        validate.positive(f"sweep[{pressure}].utilization", row.get("utilization"))
    for ratio, row in data["taper_limit"].items():
        for field in ("F", "V", "f"):
            validate.positive(f"taper_limit[{ratio}].{field}", row.get(field))

    bl, m, fa, gk = data["bolt_loads"], data["moments"], data["factors"], data["gasket"]
    arms, comp, cond, gov = data["moment_arms"], data["component_loads"], data["conditions"], data["governing"]
    pub = PUBLISHED
    compare = [
        ("W<sub>m1</sub>", f"{bl['Wm1']:.1f}", f"{pub['Wm1']:.0f}", "lbf", _pct(bl["Wm1"], pub["Wm1"])),
        ("W<sub>m2</sub>", f"{bl['Wm2']:.1f}", f"{pub['Wm2']:.0f}", "lbf", _pct(bl["Wm2"], pub["Wm2"])),
        ("A<sub>m</sub>", f"{bl['Am']:.4f}", f"{pub['Am']:.3f}", "in²", _pct(bl["Am"], pub["Am"])),
        ("A<sub>b</sub>", f"{bl['Ab']:.4f}", f"{pub['Ab']:.3f}", "in²", _pct(bl["Ab"], pub["Ab"])),
        ("M<sub>o</sub> operating", f"{m['operating']:.1f}", f"{pub['M_operating']:.0f}", "lbf·in",
         _pct(m["operating"], pub["M_operating"])),
        ("M<sub>o</sub> seating", f"{m['seating']:.1f}", f"{pub['M_seating']:.0f}", "lbf·in",
         _pct(m["seating"], pub["M_seating"])),
        *[(n, f"{fa[n]:.4f}", f"{pub[n]:.3f}", "—", _pct(fa[n], pub[n])) for n in ("T", "U", "Y", "Z")],
        *[(f"{c} {s}", f"{cond[c][s]:.1f}" if s != "J" else f"{cond[c][s]:.4f}",
           f"{pub[c][s]:.0f}" if s != "J" else f"{pub[c][s]:.3f}", "psi" if s != "J" else "—",
           _pct(cond[c][s], pub[c][s]))
          for c in ("operating", "seating") for s in ("S_H", "S_R", "S_T", "J")],
    ]
    numbers = [
        ("Effective gasket width b", f"{gk['b']:.6f}", "in", "[C, H1]"),
        ("Gasket reaction diameter G", f"{gk['G']:.6f}", "in", "[C, H1]"),
        ("Hydrostatic end force H", f"{bl['H']:.3f}", "lbf", "[C, H2]"),
        ("Joint-contact load H<sub>p</sub>", f"{bl['Hp']:.3f}", "lbf", "[C, H2]"),
        ("Operating bolt load W<sub>m1</sub>", f"{bl['Wm1']:.3f}", "lbf", "[C, H2]"),
        ("Seating bolt load W<sub>m2</sub>", f"{bl['Wm2']:.3f}", "lbf", "[C, H2]"),
        ("Required bolt area A<sub>m</sub>", f"{bl['Am']:.6f}", "in²", "[C, H2]"),
        ("Seating design bolt load W", f"{bl['W_seating']:.3f}", "lbf", "[C, H3]"),
        ("Moment arm h<sub>G</sub>", f"{arms['hG']:.6f}", "in", "[C, H3]"),
        ("Moment arm h<sub>T</sub>", f"{arms['hT']:.6f}", "in", "[C, H4]"),
        ("Load H<sub>D</sub>", f"{comp['HD']:.3f}", "lbf", "[C, H4]"),
        ("Operating moment M<sub>o</sub>", f"{m['operating']:.3f}", "lbf·in", "[C, H4]"),
        ("Seating moment M<sub>o</sub>", f"{m['seating']:.3f}", "lbf·in", "[C, H3]"),
        ("Bolt-spacing factor B<sub>sc</sub>", f"{fa['Bsc']:.6f}", "—", "[C, H5]"),
        ("Seating S<sub>H</sub> with B<sub>sc</sub>", f"{data['bolt_spacing']['seating_S_H']:.1f}", "psi", "[C, H5]"),
        ("Governing utilisation (seating S<sub>H</sub> / assumed hub limit)", f"{gov['utilization']:.6f}", "—", "[C, Table 3.1]"),
    ]
    gov_seat = cond["seating"]["S_H"] / 30000
    p_cross = gov_seat * 30000 / (cond["operating"]["S_H"] / 100)
    p_limit = 30000 / (cond["operating"]["S_H"] / 100)
    sweep_rows = [(f"{float(p):.0f}", r["governing_check"], f"{r['utilization']:.6f}", r["status"])
                  for p, r in data["sweep"].items()]
    taper_rows = [(r, f"{v['F']:.6f}", f"{v['V']:.6f}", f"{v['f']:.6f}") for r, v in data["taper_limit"].items()]
    refusal_rows = [(html.escape(k), f"<code>{html.escape(v)}</code>") for k, v in data["refusals"].items()]
    inventory = kit.inventory(PACKAGE, [
        ("calculations", "settings mapping (in, lbf, psi; integral flange; caller allowables and moduli) → "
                         "gasket b and G, bolt loads and areas, moments, App 2-7 stresses, J, 13 checks, status"),
        ("factors", "K = A/B → T, U, Y, Z (Fig 2-7.1); g0, g1, h, h0 (in) → F, V, f (Table 2-7.1)"),
        ("render", "result and inputs → self-contained HTML rating report with provenance"),
        ("workflow", "cfg mapping → summary JSON, checks CSV and HTML report on disk"),
    ])
    return [
        f"<p>The <code>structural/flange_analysis</code> rating reproduces the PVEng (2008) integral flange [P]: required bolt area {bl['Am']:.4f} in² against {bl['Ab']:.3f} in² supplied, seating moment {m['seating']:.0f} lbf·in against 269196 published, and every published stress within 0.1 %. The governing check is seating hub stress at utilisation {gov['utilization']:.6f} against min(1.5 S<sub>f</sub>, 1.5 S<sub>n</sub>) = 30000 psi (App 2-8(a)(1)). The reported pass on all {gov['n_checks']} checks applies only with the assumed neck allowables and multiplier in Table 3.1. "
        "Using π/4 and π in place of the worksheet’s 0.785 and 3.14 [P, p. 13] increases "
        "H, H<sub>p</sub> and their sum W<sub>m1</sub> by about 0.05 %. "
        "Both calculations give H<sub>D</sub> = 20,106.193 lbf. H<sub>T</sub> increases from 2,949.122 to 2,960.816 lbf (0.397 %). Fix F1 refuses a boolean temperature, oversized integers and a non-mapping input with ValueError. Findings F2 and F4 are open. Material qualification, leakage, external loads and physical validation are NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code> with the correction of this report. The package rates integral non-cast flanges, including straight hubs, by ASME VIII-1 (2019) Appendix 2 in US customary units, from geometry net of corrosion and caller-supplied allowables. Loose and lap-joint flanges, external pressure, weld and neck qualification and material selection are outside it.</p>"
        + inventory,
        "<p>Table 3.1 separates the PVEng (2008) inputs pinned in [T1] from the assumptions in the <a href='../../../../examples/workflows/flange-analysis/input.yml'>workflow example</a>.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Flange", "A 22.000 in, B 16.000 in, C 20.250 in, t 1.750 in", "[P]"),
            ("Hub", "g0 = g1 = 0.750 in (straight hub), h 0.375 in", "[P]"),
            ("Bolts", "16 × 1-8 UNC, root area 0.566 in², S<sub>a</sub> = S<sub>b</sub> = 20000 psi", "[P]"),
            ("Gasket", "m 3, y 10000 psi, b0 0.375 in, 16.250 to 17.750 in", "[P]"),
            ("Design", "P 100 psi, S<sub>f</sub> = 20000 psi, E 27.9e6 psi", "[P]"),
            ("Operating and seating", "S<sub>n</sub> = 20000 psi, sketch multiplier 1.5", "Assumed"),
            ("Sweep", "P = " + ", ".join(f"{p:g}" for p in PRESSURES_PSI) + " psi", "This report"),
        ], "Table 3.1. Inputs."),
        "<p>[C] Appendix 2 clause interpretations are assumed pending licensed confirmation. The <a href='../../../../knowledge/wikis/engineering-standards/wiki/standards/asme-sec-viii-div1-app2.md'>clause index</a> maps gasket width and reaction diameter to Table 2-5.2. The package uses b = b0 for b0 ≤ 0.25 in, otherwise 0.5√b0, with G at the mean gasket diameter or the outer diameter less 2b. For the bolt loads (App 2-5(c)), H = (π/4) G² P, H<sub>p</sub> = 2 b π G m P, W<sub>m1</sub> = H + H<sub>p</sub>, W<sub>m2</sub> = π b G y; A<sub>m</sub> = max(W<sub>m1</sub>/S<sub>b</sub>, W<sub>m2</sub>/S<sub>a</sub>) (App 2-5(d)); seating W = (A<sub>m</sub> + A<sub>b</sub>) S<sub>a</sub>/2 (App 2-5(e)). Moments: H<sub>D</sub> h<sub>D</sub> + H<sub>T</sub> h<sub>T</sub> + H<sub>G</sub> h<sub>G</sub> operating and W h<sub>G</sub> seating (Table 2-6). Factors T, U, Y, Z from K = A/B (Fig 2-7.1) and F, V, f from Table 2-7.1. Stresses by App 2-7(a) eqs. (8) to (10), limits by App 2-8(a), rigidity J with K<sub>I</sub> = 0.3 (App 2-14). The bolt-spacing factor B<sub>sc</sub> = max(1, √(C sin(π/n)/(2d + t))) multiplies the moment only when requested (App 2-6).</p>",
        f"<p>[H1] b0 = 0.375 in &gt; 0.25 in, so b = 0.5√0.375 = {gk['b']:.6f} in and G = 17.750 − 2 × {gk['b']:.6f} = {gk['G']:.6f} in.</p>"
        f"<p>[H2] H = 0.785398 × {gk['G']:.6f}² × 100 = {bl['H']:.3f} lbf. H<sub>p</sub> = 2 × {gk['b']:.6f} × π × {gk['G']:.6f} × 3 × 100 = {bl['Hp']:.3f} lbf, so W<sub>m1</sub> = {bl['Wm1']:.3f} lbf. W<sub>m2</sub> = π × {gk['b']:.6f} × {gk['G']:.6f} × 10000 = {bl['Wm2']:.3f} lbf. A<sub>m</sub> = max({bl['Wm1']:.1f}, {bl['Wm2']:.1f})/20000 = {bl['Am']:.6f} in² against A<sub>b</sub> = 16 × 0.566 = 9.056 in².</p>"
        f"<p>[H3] W = ({bl['Am']:.6f} + 9.056) × 20000/2 = {bl['W_seating']:.3f} lbf; h<sub>G</sub> = (20.250 − {gk['G']:.6f})/2 = {arms['hG']:.6f} in; seating M<sub>o</sub> = {m['seating']:.3f} lbf·in.</p>"
        f"<p>[H4] H<sub>D</sub> = 0.785398 × 16² × 100 = {comp['HD']:.3f} lbf, H<sub>T</sub> = H − H<sub>D</sub> = {comp['HT']:.3f} lbf, H<sub>G</sub> = H<sub>p</sub>. R = (20.250 − 16)/2 − 0.750 = 1.375 in, h<sub>D</sub> = R + g1/2 = 1.750 in, h<sub>T</sub> = (R + g1 + h<sub>G</sub>)/2 = {arms['hT']:.6f} in. Operating M<sub>o</sub> = {comp['HD']:.3f} × 1.750 + {comp['HT']:.3f} × {arms['hT']:.6f} + {comp['HG']:.3f} × {arms['hG']:.6f} = {m['operating']:.3f} lbf·in.</p>"
        f"<p>[H5] B<sub>sc</sub> = √(20.250 × sin(π/16)/(2 × 1.000 + 1.750)) = {fa['Bsc']:.6f}; with the correction, seating S<sub>H</sub> = {cond['seating']['S_H']:.1f} × {fa['Bsc']:.6f} = {data['bolt_spacing']['seating_S_H']:.1f} psi, utilisation {data['bolt_spacing']['governing_utilization']:.6f}.</p>"
        "<p>[H6] For a straight hub the package uses the Table 2-7.1 constants F = 0.908920, V = 0.550103, f = 1. The tapered-hub solution must approach them as g1/g0 → 1; Table 6.2 shows it does.</p>"
        f"<p>[H7] H<sub>D</sub>, H<sub>T</sub> and H<sub>G</sub> are each proportional to P, so the operating moment and operating stresses are too: S<sub>H</sub> = {cond['operating']['S_H']:.3f} × P/100 psi. Below the bolt-area crossover the seating utilisation is constant at {gov_seat:.6f}, so operating S<sub>H</sub> governs above P = {gov_seat:.6f} × 30000/{cond['operating']['S_H'] / 100:.6f} = {p_cross:.3f} psi, and it equals 30000 psi at P = {p_limit:.3f} psi. Bolt sizing and the governing stress check are separate comparisons.</p>",
        "<p>The report test [Q] checks H1 to H5 and H7 against closed forms recomputed in the test (relative 1e-12), the published values [P] (0.1 % on loads, moments and stresses, 0.0006 on factors, 0.0005 on J), the uniform-hub limit H6 (1e-5 at g1/g0 = 1.00001) and the refusals. A negative control regenerates a consistent report with a wrong seating moment and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. Fix F1 has its own tests [T2], which fail on the reviewed revision; the package tests [T1] still pass.</p>"
        + kit.table(["Quantity", "This package", "PVEng (2008)", "Unit", "Difference"], compare,
                    "Table 6.1. The package against the published example [P]. Operating load and moment differences reflect the use of π/4 and π in place of 0.785 and 3.14. The seating load and moment agree with the published values to the nearest lbf and lbf·in, respectively.")
        + kit.table(["g1/g0", "F", "V", "f"], taper_rows,
                    "Table 6.2. Tapered-hub factors approaching the straight-hub constants 0.908920, 0.550103 and 1 [H6].")
        + kit.table(["Input", "Message"], refusal_rows, "Table 6.3. Inputs the rating refuses, with the message raised."),
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10).")
        + kit.table(["P (psi)", "Governing check", "Utilisation", "Status"], sweep_rows,
                    f"Table 7.2. Pressure sweep on the same flange. While the gasket seating load W<sub>m2</sub>, independent of P, sets A<sub>m</sub>, seating S<sub>H</sub> utilisation stays at {gov_seat:.6f}. Operating S<sub>H</sub> utilisation rises in proportion to P, so it governs above P = {p_cross:.2f} psi and reaches 1.5 S<sub>f</sub> = 30000 psi at P = {p_limit:.2f} psi [H7]. At 500 psi W<sub>m2</sub> still sets A<sub>m</sub> while operating S<sub>H</sub> governs."),
        "<p>F1 (corrected). <code>temperature_F</code> was checked with <code>float()</code>, so <code>true</code> passed as a reported 1 °F and was echoed into the report; a numeric string also passed. An integer too large for a float raised <code>OverflowError</code>, and a list or <code>None</code> in place of the settings raised <code>AttributeError</code>, where the module documents <code>ValueError</code>. A temperature must now be a finite real number or null, oversized numbers raise <code>ValueError</code> naming the field, and a non-mapping input raises <code>ValueError</code>. Tests [T2] fail on the reviewed revision.</p>"
        "<p>F2 (open). <code>bolts.count</code> is accepted only when <code>type(count) is int</code>, so a numpy integer from a table is refused, while other inputs accept numpy numbers. The rule is strict rather than wrong; it is left as is.</p>"
        "<p>F3 (fixed). An existing summary JSON, checks CSV or HTML report blocks the run before writing unless <code>outputs.overwrite</code> is true.</p>"
        "<p>F4 (open). Whether the Appendix 2 text prints π or the rounded 0.785 and 3.14 is not established, because the standard text is not held; the package follows desk decision PRO-139 (#5467), which gives the higher required bolt load.</p>"
        "<p>NOT_EVALUATED: material allowables at temperature, neck and weld qualification, external loads and external pressure, fatigue, leakage tightness, loose and lap-joint flanges, and physical validation. Engineer sign-off on the golden values is required before use.</p>",
        "<p>F4 should be closed against the licensed ASME VIII-1 edition by an engineer who holds it. A second published example with a tapered hub would test Table 2-7.1 beyond the straight-hub constants.</p>",
        f"<ul><li>[C] {kit.source_link(PACKAGE + '/calculations.py')}: loads, moments, stresses, checks; ASME VIII-1 (2019) Appendix 2 clause numbers only.</li>"
        f"<li>[F] {kit.source_link(PACKAGE + '/factors.py')}: Fig 2-7.1 and Table 2-7.1 factors.</li>"
        "<li>[P] PVEng, <em>Loads on Flanges – The ASME Way</em> (2008), pp. 12 to 14: inputs and published values, as pinned in [T1].</li>"
        f"<li>[T1] {kit.source_link('tests/structural/test_flange_analysis.py')}: published-value tests of the package.</li>"
        f"<li>[T2] {kit.source_link('tests/structural/test_flange_analysis_inputs_7990.py')}: tests of fix F1.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H7]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
