"""Build three marine drilling riser static configurations; --check compares bytes.

Issue 3944. Each case uses a uniform bare pipe. Calculations
reuse drilling_riser.stackup, riser_response and global_model.hand_checks;
the comparators below use math and supplied scalars only.

Comparator (pinned tensioned beam-column, constant T, uniform w, k = sqrt(T/EI)):
lower slope = X/L + (w/T)(L/2 - tanh(kL/2)/k), upper slope = X/L - (same term),
midspan moment |M| = (EI w/T)(1 - 1/cosh(kL/2)). Pure offset gives rigid tilt X/L
and zero moment; pure current gives a lower slope near wL/(2T).
"""

import json
import math
from pathlib import Path
import sys

import yaml

ROOT = Path(__file__).resolve().parents[2]
INPUT = Path("examples/workflows/riser-worked-configurations/drilling-762m.yml")
OUTPUT = Path("docs/domains/risers/worked-configurations")
INCH_M = 0.0254  # exact; NIST SP 811 (2008 edition), Appendix B.9
STATIC_RELATIVE_TOLERANCE = 1e-9
N_MODES, N_ELEMENTS, EXAGGERATION = 5, 254, 5


def closed_form_static(length, offset, tension, ei, load):
    """Independent closed form of the static response (math only)."""
    k = math.sqrt(tension / ei)
    current = load / tension * (length / 2 - math.tanh(k * length / 2) / k)
    return {"angle_lower_rad": offset / length + current, "angle_upper_rad": offset / length - current,
            "max_moment_nm": abs(ei * load / tension * (1 - 1 / math.cosh(k * length / 2)))}


def string_lower_angle(length, offset, top, bottom, load):
    """Taut string, T(z) = Tb + q z: T y' = C - w z, C from the top offset (#4860).

    C = [X + w (L/q - Tb ln(Tt/Tb)/q^2)] q / ln(Tt/Tb); lower slope C/Tb.
    """
    q, log = (top - bottom) / length, math.log(top / bottom)
    return (offset + load * (length / q - bottom * log / q**2)) * q / log / bottom


def agree(reference, value, scale):
    return abs(value - reference) <= STATIC_RELATIVE_TOLERANCE * max(abs(reference), scale)


def beside_verdict(value, decimals, failed, crosses, sign="+"):
    """Format a value shown beside a verdict; a failed check gains digits until the
    displayed value visibly crosses its limit (1.004 never reads 1.00 beside a fail, #5438)."""
    for places in range(decimals, decimals + 4):
        text = format(value, f"{sign}.{places}f")
        if not failed or crosses(float(text)):
            break
    return text


def limit_text(check):
    """Status with its signed margin; a violated margin never displays as -0.000."""
    margin = beside_verdict(check["margin_deg"], 3, check["status"] != "pass", lambda m: m < 0)
    return f"{check['status']} ({margin})"


def angle_text(angle, checks):
    """Lower angle at three decimals, more when a violated limit would read as equal."""
    failed = [c for c in checks if c["status"] != "pass"]
    limit = min((c["limit_deg"] for c in failed), default=None)
    return beside_verdict(angle, 3, bool(failed), lambda a: abs(a) > limit, sign="")


def period_status(beam, string, bending, tolerance, string_limit):
    """Two period methods as mutual comparators; a disagreement is reported."""
    difference = (string - beam) / beam
    if bending > string_limit:
        return difference, "not compared: bending-influenced mode"
    return difference, "agree" if abs(difference) <= tolerance else "disagree: reported, not established"


def load_case(root=ROOT, source=INPUT):
    """Read the case inputs and the cited 21 in joint files (all must agree)."""
    doc = yaml.safe_load((root / source).read_text(encoding="utf-8"))
    geometry = {(g["Nominal_OD"], g["Design_WT"]) for g in (
        yaml.safe_load((root / p).read_text(encoding="utf-8"))["Outer_Pipe"]["Geometry"]
        for p in doc["section_files"])}
    if len(geometry) != 1:
        raise ValueError(f"section files disagree: {sorted(geometry)}")
    return doc, {k: v["value"] for k, v in doc["inputs"].items()}, *geometry.pop()


def build_results(root=ROOT, source=INPUT):
    from digitalmodel.drilling_riser.global_model.hand_checks import (
        BeamSegment, tensioned_beam_periods, wkb_string_periods)
    from digitalmodel.drilling_riser.global_model.spec import tube_section
    from digitalmodel.drilling_riser.riser_response import solve_static_response
    from digitalmodel.drilling_riser.stackup import (
        effective_tension, minimum_slip_ring_tension, top_tension_required)

    doc, v, od_in, wt_in = load_case(root, source)
    od, wall, g, length = od_in * INCH_M, wt_in * INCH_M, v["gravity_m_s2"], v["length_m"]
    rho_s, rho_w, rho_m = v["steel_density_kg_m3"], v["seawater_density_kg_m3"], v["mud_density_kg_m3"]
    section = tube_section(od_m=od, wall_m=wall, youngs_modulus_pa=v["youngs_modulus_pa"])
    ei, bore = section["ei_nm2"], math.pi / 4 * section["id_m"] ** 2
    ws_kn = section["area_m2"] * (rho_s - rho_w) * g * length / 1000  # flooded steel apparent weight

    def slip_ring(f_wt, f_bt):  # fluid head counted once, through Ai*(dm*Hm - dw*Hw)
        return minimum_slip_ring_tension(ws_kn, v["buoyancy_uplift_n"] / 1000, bore, rho_m * g / 1000, length,
                                         rho_w * g / 1000, v["water_depth_m"], f_wt=f_wt, f_bt=f_bt)

    minimum_kn, apparent_kn = slip_ring(v["f_wt"], v["f_bt"]), slip_ring(1.0, 1.0)
    load = 0.5 * rho_w * v["drag_coefficient"] * od * v["current_speed_m_s"] ** 2
    mass = section["area_m2"] * rho_s + bore * rho_m + v["added_mass_coefficient"] * rho_w * math.pi / 4 * od**2

    def tension_state(ratio):
        top = top_tension_required(minimum_kn, dynamic_factor=ratio)
        profile = [effective_tension(top, apparent_kn, i / 4) for i in range(5)]
        return {"tension_ratio": ratio, "top_tension_kn": top, "effective_tension_kn": profile,
                "mean_tension_kn": profile[2], "top_tension_margin_kn": top - minimum_kn,
                "effective_tension_status": "pass" if min(profile) > 0 else "violation"}

    def response(state, fraction, with_shape=False):
        tension, offset = state["mean_tension_kn"] * 1000, fraction * v["water_depth_m"]
        r = solve_static_response(length_m=length, top_offset_m=offset, tension_n=tension, ei_nm2=ei,
                                  current_load_n_per_m=load, constant_tension=True)
        ref = closed_form_static(length, offset, tension, ei, load)
        scale = offset / length + load * length / (2 * tension)
        row = {"offset_fraction": fraction, "offset_m": offset, "angle_lower_deg": r.angle_lower_deg,
               "angle_upper_deg": r.angle_upper_deg, "max_moment_knm": r.max_bending_moment_nm / 1000,
               "comparator": {"angle_lower_deg": math.degrees(ref["angle_lower_rad"]),
                              "angle_upper_deg": math.degrees(ref["angle_upper_rad"]),
                              "max_moment_knm": ref["max_moment_nm"] / 1000,
                              "status": "pass" if agree(ref["angle_lower_rad"], r.angle_lower_rad, scale)
                              and agree(ref["angle_upper_rad"], r.angle_upper_rad, scale)
                              and agree(ref["max_moment_nm"], r.max_bending_moment_nm, ei * load / tension)
                              else "violation"}}
        for kind in ("mean", "max"):
            limit = v[f"flexjoint_{kind}_limit_deg"]
            row[f"lower_angle_{kind}_limit"] = {"limit_deg": limit, "margin_deg": limit - abs(r.angle_lower_deg),
                                                "status": "pass" if abs(r.angle_lower_deg) <= limit else "violation"}
        top_n, bottom_n = state["effective_tension_kn"][0] * 1000, state["effective_tension_kn"][-1] * 1000
        rv = solve_static_response(length_m=length, top_offset_m=offset, tension_n=top_n, ei_nm2=ei,
                                   current_load_n_per_m=load, bottom_tension_n=bottom_n)
        row["varying_tension"] = {
            "top_tension_kn": top_n / 1000, "bottom_tension_kn": bottom_n / 1000,
            "angle_lower_deg": rv.angle_lower_deg, "angle_upper_deg": rv.angle_upper_deg,
            "max_moment_knm": rv.max_bending_moment_nm / 1000,
            "string_angle_lower_deg": math.degrees(string_lower_angle(length, offset, top_n, bottom_n, load)),
            "change_from_constant_deg": rv.angle_lower_deg - r.angle_lower_deg,
            "small_angle_exceeded": rv.small_angle_exceeded}
        for kind in ("mean", "max"):
            limit = v[f"flexjoint_{kind}_limit_deg"]
            row["varying_tension"][f"lower_angle_{kind}_limit"] = {
                "limit_deg": limit, "margin_deg": limit - abs(rv.angle_lower_deg),
                "status": "pass" if abs(rv.angle_lower_deg) <= limit else "violation"}
        if with_shape:
            row["shape_m"] = [[float(r.z_m[i]), float(r.deflection_m[i])] for i in range(0, len(r.z_m), 20)]
        return row

    base = tension_state(v["base_tension_ratio"])
    base["static_response"] = [response(base, f, True) for f in v["offset_fractions"]]
    te = [t * 1000 for t in base["effective_tension_kn"]]
    step = length / N_ELEMENTS
    segments = [BeamSegment(step, ei, te[0] + (te[-1] - te[0]) * i / N_ELEMENTS,
                            te[0] + (te[-1] - te[0]) * (i + 1) / N_ELEMENTS, mass) for i in range(N_ELEMENTS)]
    beam, string = tensioned_beam_periods(segments, N_MODES), wkb_string_periods(segments, N_MODES)
    periods = []
    for n in range(1, N_MODES + 1):
        bending = ei * (n * math.pi / length) ** 2 / te[-1]
        diff, status = period_status(beam[n - 1], string[n - 1], bending, v["period_relative_tolerance"],
                                     v["string_dominated_limit"])
        periods.append({"mode": n, "beam_period_s": beam[n - 1], "wkb_period_s": string[n - 1],
                        "bending_parameter": bending, "relative_difference": diff, "status": status})
    sensitivity = []
    for ratio in v["sensitivity_tension_ratios"]:
        state = tension_state(ratio)
        for row, ref in zip((response(state, f) for f in v["offset_fractions"]), base["static_response"]):
            sensitivity.append({"tension_ratio": ratio, "top_tension_kn": state["top_tension_kn"],
                                "offset_fraction": row["offset_fraction"], "angle_lower_deg": row["angle_lower_deg"],
                                "change_percent": 100 * (row["angle_lower_deg"] / ref["angle_lower_deg"] - 1)})
    tension, offset = base["mean_tension_kn"] * 1000, v["offset_fractions"][-1] * v["water_depth_m"]
    tilt = solve_static_response(length_m=length, top_offset_m=offset, tension_n=tension, ei_nm2=ei,
                                 current_load_n_per_m=0.0, constant_tension=True)
    drag = solve_static_response(length_m=length, top_offset_m=0.0, tension_n=tension, ei_nm2=ei,
                                 current_load_n_per_m=load, constant_tension=True)
    limits = {"offset_only": {"offset_m": offset, "angle_lower_rad": tilt.angle_lower_rad,
                              "angle_upper_rad": tilt.angle_upper_rad, "rigid_tilt_rad": offset / length,
                              "max_moment_nm": tilt.max_bending_moment_nm},
              "current_only": {"angle_lower_rad": drag.angle_lower_rad,
                               "closed_form_rad": closed_form_static(length, 0.0, tension, ei, load)["angle_lower_rad"],
                               "string_limit_rad": load * length / (2 * tension)}}
    return {"tier": "STATIC SCREEN", "case_id": doc["case_id"], "section_files": doc["section_files"],
            "inputs": doc["inputs"],
            "section": {"od_in": od_in, "wall_in": wt_in, "od_m": od, "wall_m": wall, "ei_nm2": ei,
                        "steel_area_m2": section["area_m2"], "bore_area_m2": bore, "mass_per_m_kg": mass},
            "tension": {"submerged_steel_weight_kn": ws_kn, "apparent_weight_kn": apparent_kn,
                        "minimum_slip_ring_tension_kn": minimum_kn},
            "current_load_n_per_m": load, "base": base, "closed_form_limits": limits, "periods": periods,
            "sensitivity": sensitivity}


def round_values(value):
    if isinstance(value, float):
        if not math.isfinite(value):
            raise ValueError("nonfinite generated value")
        # Round to 12 digits first: a value on a 6-digit half-point (the
        # current load is 82.01025 N/m) otherwise flips its last digit with
        # one unit of floating-point noise between runners (issue #5482).
        return float(format(float(format(value, ".12g")), ".6g")) if value else 0.0
    if isinstance(value, dict):
        return {key: round_values(item) for key, item in value.items()}
    if isinstance(value, list):
        return [round_values(item) for item in value]
    return value


def table(header, rows, caption):
    lines = ["| " + " | ".join(header) + " |", "|" + "---|" * len(header)]
    lines += ["| " + " | ".join(str(c) for c in row) + " |" for row in rows]
    return "\n".join(lines) + f"\n\n{caption}\n\n"


def render_svg(data):
    """Elevation from tension ring (top) to wellhead; lateral scale exaggerated."""
    length = data["inputs"]["length_m"]["value"]
    s, x0 = 400 / length, 60
    parts = ['<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 420 500" width="420" height="500">',
             '<g fill="none" stroke="currentColor" font-family="sans-serif" font-size="12">',
             f'<line x1="{x0}" y1="40" x2="{x0}" y2="440" stroke-dasharray="2 4"/>']
    for i, (row, dash) in enumerate(zip(data["base"]["static_response"], ("", "8 4", "2 2"))):
        points = " ".join(f"{x0 + EXAGGERATION * s * y:.1f},{440 - s * z:.1f}" for z, y in row["shape_m"])
        parts += [f'<polyline points="{points}" stroke-dasharray="{dash}" stroke-width="2"/>',
                  f'<line x1="260" y1="{70 + 16 * i}" x2="290" y2="{70 + 16 * i}" stroke-dasharray="{dash}" stroke-width="2"/>',
                  f'<text x="296" y="{74 + 16 * i}" fill="currentColor" stroke="none">'
                  f'{100 * row["offset_fraction"]:.0f} % offset</text>']
    parts += ['<text x="10" y="30" fill="currentColor" stroke="none">Tension ring / upper flex joint</text>',
              '<text x="10" y="460" fill="currentColor" stroke="none">Lower flex joint / wellhead</text>',
              f'<text x="10" y="485" fill="currentColor" stroke="none">Lateral scale {EXAGGERATION} times the '
              f'vertical scale ({length:.0f} m drawn as 400 px)</text>', "</g>", "</svg>"]
    return "\n".join(parts) + "\n"


def render_report(data):
    """Markdown report; every result is bound to a criterion and a comparator."""
    inp, sec, ten, base = data["inputs"], data["section"], data["tension"], data["base"]
    cf, val = data["closed_form_limits"], {k: i["value"] for k, i in data["inputs"].items()}
    ratio, mean_limit, max_limit = val["base_tension_ratio"], val["flexjoint_mean_limit_deg"], val["flexjoint_max_limit_deg"]
    text = (f"# Marine drilling riser worked configuration: {val['length_m']:.0f} m static tier\n\n## Summary\n\n"
            "Generic bare-pipe drilling riser, issue 3944. Static response uses "
            "`riser_response.solve_static_response`; tension uses `stackup`; periods use `global_model.hand_checks`. "
            "No licensed solver and no project data are used. Each result below is bound to a criterion and a "
            "comparator and is a static screening value only.\n\n## Inputs and basis\n\nSection files (each read; all "
            "three hold `Nominal_OD: 21` and `Design_WT : 0.875` under `Outer_Pipe.Geometry`): "
            + ", ".join(f"`{p}`" for p in data["section_files"]) + ". Inch to metre: 0.0254 m exactly, "
            "NIST SP 811 (2008 edition), Appendix B.9.\n\n")
    rows = [[k, ", ".join(map(str, i["value"])) if isinstance(i["value"], list) else i["value"], i["unit"],
             i["status"], i["source"]] for k, i in inp.items()]
    text += table(["Input", "Value", "Unit", "Status", "Source"], rows, "Table 1. Case inputs with unit, status and source.")
    text += table(["Property", "Value"], [
        ["Outer diameter", f"{sec['od_in']:.3f} in ({1000 * sec['od_m']:.3f} mm), cited section files"],
        ["Wall thickness", f"{sec['wall_in']:.3f} in ({1000 * sec['wall_m']:.3f} mm), cited section files"],
        ["Bending stiffness EI", f"{sec['ei_nm2']:.4g} N.m2 (`global_model.spec.tube_section`)"],
        ["Steel area / bore area", f"{sec['steel_area_m2']:.5f} m2 / {sec['bore_area_m2']:.5f} m2"],
        ["Mass per metre incl. mud and added mass", f"{sec['mass_per_m_kg']:.1f} kg/m"]],
        "Table 2. Section properties from the cited 21 in joint files; bare pipe, no buoyancy.")
    text += "## Tension budget\n\n" + table(["Quantity", "Value (kN)", "Basis"], [
        ["Flooded steel apparent weight Ws", f"{ten['submerged_steel_weight_kn']:.1f}", "A_steel (rho_s - rho_w) g L"],
        ["Apparent weight with mud head", f"{ten['apparent_weight_kn']:.1f}", "`minimum_slip_ring_tension` with f_wt = f_bt = 1"],
        ["Minimum slip-ring tension T_SRmin", f"{ten['minimum_slip_ring_tension_kn']:.1f}",
         "`minimum_slip_ring_tension`, ABS Guidance Notes on Drilling Riser Analysis (2017), Section 3, Subsection 3, item iii), Eq. (3.2)"],
        [f"Applied top tension (ratio {ratio}, assumed)", f"{base['top_tension_kn']:.1f}",
         f"`top_tension_required(T_SRmin, dynamic_factor={ratio})`"],
        ["Effective tension, top to bottom", " / ".join(f"{t:.1f}" for t in base["effective_tension_kn"]), "`effective_tension` at 0, 0.25, 0.5, 0.75, 1 L"]],
        f"Table 3. Tension budget. Criterion: applied top tension >= T_SRmin, margin {base['top_tension_margin_kn']:.1f} kN; "
        f"criterion effective tension > 0 along the string: {base['effective_tension_status']}. Fluid head is counted once, "
        "through Ai (dm Hm - dw Hw).")
    text += ("## Static response\n\nUniform current load w = 0.5 rho Cd D U^2 = 0.5 x "
             f"{val['seawater_density_kg_m3']} x {val['drag_coefficient']} x {sec['od_m']:.4f} x "
             f"{val['current_speed_m_s']}^2 = {data['current_load_n_per_m']:.2f} N/m (rho, Cd and U assumed; D cited), "
             "collinear with the vessel offset. The "
             f"constant tension of the beam-column is the mid-length effective tension, {base['mean_tension_kn']:.1f} kN "
             "(screening simplification; Table 4a gives the varying-tension values). Flex-joint angle criteria name API RP 16Q as the method basis; the "
             "limit values are inputs marked assumed (Table 1). The maximum-limit check covers the static angle only.\n\n")
    rows = [[f"{100 * r['offset_fraction']:.0f} % ({r['offset_m']:.2f} m)",
             angle_text(r["angle_lower_deg"], [r["lower_angle_mean_limit"], r["lower_angle_max_limit"]]),
             f"{r['comparator']['angle_lower_deg']:.3f}", f"{r['angle_upper_deg']:.3f}", f"{r['max_moment_knm']:.2f}",
             r["comparator"]["status"],
             limit_text(r["lower_angle_mean_limit"]), limit_text(r["lower_angle_max_limit"])]
            for r in base["static_response"]]
    text += table(["Offset", "Lower angle (deg)", "Closed form (deg)", "Upper angle (deg)", "Max moment (kN.m)",
                   "Comparator", f"Mean limit {mean_limit} deg (margin)", f"Max limit {max_limit} deg (margin)"], rows,
                  f"Table 4. Static response at ratio {ratio}. Comparator: closed form in the builder docstring, relative "
                  f"tolerance {STATIC_RELATIVE_TOLERANCE:g}. The 2 % margin is small and depends on the assumed current.")
    rows = [[f"{100 * r['offset_fraction']:.0f} % ({r['offset_m']:.2f} m)", f"{r['angle_lower_deg']:.3f}",
             angle_text(r["varying_tension"]["angle_lower_deg"], [r["varying_tension"]["lower_angle_mean_limit"],
                                                                  r["varying_tension"]["lower_angle_max_limit"]]),
             f"{r['varying_tension']['string_angle_lower_deg']:.3f}",
             f"{r['varying_tension']['angle_upper_deg']:.3f}", f"{r['varying_tension']['max_moment_knm']:.2f}",
             limit_text(r["varying_tension"]["lower_angle_mean_limit"]),
             limit_text(r["varying_tension"]["lower_angle_max_limit"])]
            for r in base["static_response"]]
    vt = base["static_response"][0]["varying_tension"]
    text += ("Tension varying along the riser (#4860). The effective tension falls linearly from "
             f"{vt['top_tension_kn']:.1f} kN at the top to {vt['bottom_tension_kn']:.1f} kN at the lower flex joint "
             "(Table 3). The constant mid-length tension of Table 4 understates the lower flex-joint angle; Table 4a "
             "gives the same cases with the varying tension (`solve_static_response(..., bottom_tension_n=...)`). "
             "The taut-string value is the hand comparator; the beam value lies below it by the pinned-end "
             "bending layer.\n\n")
    text += table(["Offset", "Lower angle, constant T (deg)", "Lower angle, varying T (deg)", "Taut string (deg)",
                   "Upper angle, varying T (deg)", "Max moment, varying T (kN.m)",
                   f"Mean limit {mean_limit} deg (margin)", f"Max limit {max_limit} deg (margin)"], rows,
                  f"Table 4a. Static response at ratio {ratio} with effective tension varying linearly from top to "
                  "bottom. Taut string: T y' = C - w z with C = [X + w (L/q - Tb ln(Tt/Tb)/q^2)] q / ln(Tt/Tb), "
                  "lower angle C/Tb.")
    oo, co = cf["offset_only"], cf["current_only"]
    text += (f"Closed-form limits at the base tension: pure offset {oo['offset_m']:.2f} m gives lower and upper angles "
             f"{oo['angle_lower_rad']:.6f} and {oo['angle_upper_rad']:.6f} rad against rigid tilt X/L = "
             f"{oo['rigid_tilt_rad']:.6f} rad and maximum moment {oo['max_moment_nm']:.3g} N.m against zero; pure current "
             f"gives {co['angle_lower_rad']:.6f} rad against the closed form {co['closed_form_rad']:.6f} rad and the "
             f"string limit wL/(2T) = {co['string_limit_rad']:.6f} rad.\n\n")
    text += render_svg(data) + (f"\nFigure 1. Elevation from tension ring to wellhead at ratio {ratio} with current; "
                                f"the dotted line is the undeflected axis; lateral scale exaggerated {EXAGGERATION} times.\n\n")
    rows = [[p["mode"], f"{p['beam_period_s']:.3f}", f"{p['wkb_period_s']:.3f}", f"{p['bending_parameter']:.4f}",
             beside_verdict(100 * p["relative_difference"], 2, p["status"].startswith("disagree"),
                            lambda d: abs(d) > 100 * val["period_relative_tolerance"]),
             p["status"]] for p in data["periods"]]
    text += "## Lateral natural periods\n\n" + table(
        ["Mode", "Tensioned beam (s)", "WKB string (s)", "EI(n pi/L)^2/T_bottom", "Difference (%)", "Status"], rows,
        f"Table 5. Two methods as mutual comparators: `tensioned_beam_periods` ({N_ELEMENTS} pinned-pinned elements, "
        "linear effective tension, structure, mud and added mass) and `wkb_string_periods`. Tolerance "
        f"{100 * val['period_relative_tolerance']:g} % (assumed) for string-dominated modes (bending parameter <= "
        f"{val['string_dominated_limit']}); other modes are reported, not compared.")
    rows = [[r["tension_ratio"], f"{r['top_tension_kn']:.1f}", f"{100 * r['offset_fraction']:.0f} %",
             f"{r['angle_lower_deg']:.3f}", f"{r['change_percent']:+.2f}"] for r in data["sensitivity"]]
    text += "## Top-tension sensitivity\n\n" + table(
        ["Ratio to T_SRmin", "Top tension (kN)", "Offset", "Lower angle (deg)", f"Change against ratio {ratio} (%)"], rows,
        "Table 6. Lower flex-joint angle sensitivity; only the current term depends on tension, so offset tilt is unchanged.")
    return text + """## What is not established

- Dynamic response, riser recoil, hang-off and VIV are not established by this static tier; wave and vessel motion histories, a qualified dynamic model, disconnect sequences and current profiles with modal response are absent. The solver tier is the generic drilling riser campaign under `docs/domains/orcaflex/library/campaigns/generic-drilling-riser/`; that campaign concerns a separate 1020 m template and is not evidence for this case.
- The flex-joint limits are the API RP 16Q (1993) §3.3.2, Table 3.1 drilling values, and the repository crosswalk revision for API RP 16Q is `1993`. Their use for this generic configuration is not established; no equipment or operating basis for the case is held, so both limits are labelled assumed.
- Stress, stack and conductor loads, buoyancy modules and variable sections are not established in this slice.

## Reproduce appendix

```bash
PYTHONPATH=src uv run --no-sync python scripts/riser_capability/build_drilling_riser_worked_configurations.py
PYTHONPATH=src uv run --no-sync python scripts/riser_capability/build_drilling_riser_worked_configurations.py --check
PYTHONPATH=src uv run --no-sync python -m pytest tests/riser_capability/test_drilling_riser_worked_configurations.py -q
uv run --no-sync python scripts/enforcement/check-engineering-register.py docs/domains/risers/worked-configurations/drilling-riser-worked-configurations.md
```

## Run-it-yourself prompt

> In this repository, read the engineering register and the drilling riser worked-configuration builder. Rerun the builder, its --check mode, its tests and the register check with the commands above. Change one assumed input in `examples/workflows/riser-worked-configurations/drilling-762m.yml`, regenerate, and report each criterion with its limit, computed value and comparator. Use no project data, network, commits or pushes.
"""


def build_outputs(root=ROOT):
    outputs = {}
    for depth in (762, 1524, 3048):
        source = INPUT.with_name(f"drilling-{depth}m.yml")
        data = round_values(build_results(root, source))
        stem = "drilling-riser" + ("" if depth == 762 else f"-{depth}m")
        report = render_report(data).replace(INPUT.name, source.name)
        outputs[OUTPUT / f"{stem}-results.json"] = result_json(data)
        outputs[OUTPUT / f"{stem}-worked-configurations.md"] = report
        outputs[OUTPUT / "figures" / f"drilling-{depth}m.svg"] = render_svg(data).strip() + "\n"
    return outputs


def result_json(data):
    text = "{\n" + ",\n".join(f"{json.dumps(k)}: {json.dumps(data[k], sort_keys=True, allow_nan=False)}"
                              for k in sorted(data)) + "\n}\n"
    return text


def write_or_check(outputs, root=ROOT, check=False):
    """--check is read-only and fails when a committed output drifts."""
    differences = []
    for relative, content in outputs.items():
        path, expected = root / relative, content.encode("utf-8")
        if check:
            if not path.is_file() or path.read_bytes() != expected:
                differences.append(relative.as_posix())
        else:
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(expected)
    if differences:
        print("DIFFER: " + ", ".join(differences))
        return 1
    print(f"{'CHECK PASS' if check else 'WROTE'}: {len(outputs)} files")
    return 0


if __name__ == "__main__":
    if sys.argv[1:] not in ([], ["--check"]):
        raise SystemExit("usage: build_drilling_riser_worked_configurations.py [--check]")
    raise SystemExit(write_or_check(build_outputs(), check="--check" in sys.argv))
