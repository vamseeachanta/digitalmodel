"""Open-water completion/workover (C/WO) riser worked configurations: three depth cases (#3945).

With no paths, build the committed studies. The tension-only interface reads one case (``--input``), evaluates the existing solver-free
``open_water.tension_references`` and writes a JSON record and an HTML report to ``--output-dir``.
``--check`` regenerates both in memory and fails when the files in ``--output-dir`` differ.

Independent comparator: ``ledger`` recomputes the vertical effective-tension chain from the input
section weights with ``math`` only (no package import). Per section, submerged weight is
g * ((m + rho_c * pi/4 * ID**2) * L - rho_w * V * L_wet), with L_wet the part below z = 0; the
tension frame (in air) and the rotary body are subtracted as point weights. Lateral periods, the EDP
release reference, the 2 % offset stress-joint utilisation, its top-tension sensitivity and the
schematics are later slices; the report names each as not established with the missing evidence.
"""

import html
import importlib.util
import json
import math
from pathlib import Path
import re
import shlex
import sys

import yaml

HERE = Path(__file__).resolve().parent
G = 9.80665  # m/s2, standard acceleration of free fall: NIST SP 811 (2008), Appendix B.8
RELATIVE_TOLERANCE = 1e-9
STATUSES = {"cited", "assumed"}
CRITERIA_INPUTS = {"tensioner_rating_n": "N", "minimum_effective_tension_n": "N"}
EXPLICIT_SPEC_FIELDS = ("rotary_z_m", "rotary_mass_kg", "wellhead_datum_z_m")
EXPLICIT_SECTION_FIELDS = ("length_m", "mass_per_m_kg", "displaced_volume_per_m_m3", "bore_id_m")
NOT_COVERED = ("Dynamic response (wave and vessel motion) is not covered here; it is a separate issue.",
               "Weak-link sizing is not covered here; it is a separate issue.",
               "A landing string inside a drilling riser is not covered here; it is a separate issue.")
NOT_ESTABLISHED = {
    "stress_joint_offset_utilisation": "a lateral beam solution of the stress joint under a 2 % vessel offset; the "
    "vertical tension chain carries no bending. Method family ISO 13628-7 / API RP 17G is named only; no edition "
    "or clause value is held in the repository",
    "top_tension_sensitivity": "the stress-joint utilisation above, against which the percentage change is defined",
    "lateral_periods": "reference_periods (free frame, rotary hold, clamped datum) has no independent comparator with "
    "equivalent boundaries; wkb_string_periods is pinned-pinned",
    "edp_release": "release_reference is a rigid-body idealisation returning callables; a release time history",
    "schematic": "the elevation schematic (tension frame to wellhead) belongs to the three-case slice",
}


def _scr_builder():
    """Reuse the merged worked-configuration helpers (round_values, write_or_check)."""
    spec = importlib.util.spec_from_file_location("scr_worked_builder", HERE / "build_scr_slwr_worked_configurations.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def validate_input(document):
    """Every consumed value is explicit; every criterion input carries a unit, a status and a source."""
    case_id = document.get("case_id")
    if not isinstance(case_id, str) or not re.fullmatch(r"[a-z0-9][a-z0-9-]*", case_id):
        raise ValueError("case_id must be lower-case letters, digits and hyphens")
    if not document.get("data_basis"):
        raise ValueError("data_basis is required")
    spec, criteria = document.get("spec") or {}, document.get("criteria") or {}
    missing = [f for f in EXPLICIT_SPEC_FIELDS if f not in spec]
    missing += [f"{group}[{i}].{f}" for group in ("upper", "riser", "stack")
                for i, s in enumerate(spec.get(group, [])) for f in EXPLICIT_SECTION_FIELDS if f not in s]
    if missing:
        raise ValueError(f"consumed spec fields must be explicit: {missing}")
    for name, unit in CRITERIA_INPUTS.items():
        item = criteria.get(name)
        if (not isinstance(item, dict) or not isinstance(item.get("value"), (int, float))
                or isinstance(item.get("value"), bool)):
            raise ValueError(f"criteria.{name} needs a numeric value")
        if item.get("unit") != unit or item.get("status") not in STATUSES or not item.get("source"):
            raise ValueError(f"criteria.{name} needs unit {unit}, status cited|assumed and a source")


# Comparator section: math and the input mapping only; no digitalmodel import.
def ledger(spec):
    """Effective tension at the rotary, stress-joint base, EDP connector and stack base from section weights."""
    rho_w, rho_c = spec["environment"]["water_density_kg_m3"], spec["contents"]["density_kg_m3"]
    tension = spec["tensioners"]["total_vertical_tension_n"] - spec["tension_frame"]["mass_kg"] * G
    z, out = spec["tension_frame"]["z_m"], {}
    for group in ("upper", "riser", "stack"):
        for index, s in enumerate(spec[group]):
            bottom = z - s["length_m"]
            wet = max(0.0, min(z, 0.0) - bottom)
            mass = (s["mass_per_m_kg"] + rho_c * math.pi * s["bore_id_m"] ** 2 / 4) * s["length_m"]
            tension -= (mass - rho_w * s["displaced_volume_per_m_m3"] * wet) * G
            z = bottom
            if group == "riser" and index == len(spec["riser"]) - 2:
                out["stress_joint_base_n"] = tension
        if group == "upper":
            out["rotary_n"] = tension
            tension -= spec["rotary_mass_kg"] * G  # rotary body rides on the string (free along z)
            z = spec["rotary_z_m"]  # the reference restarts here within the model's closure tolerance
        elif group == "riser":
            out["edp_bottom_n"] = tension
    out["stack_bottom_n"] = tension
    out["released_weight_n"] = spec["tensioners"]["total_vertical_tension_n"] - out["edp_bottom_n"]
    return out


def compare(reference, comparator):
    """Relative agreement at RELATIVE_TOLERANCE on the magnitude of the reference (floor 1 N)."""
    rows = {}
    for name, value in comparator.items():
        difference = reference[name] - value
        ok = abs(difference) <= RELATIVE_TOLERANCE * max(abs(reference[name]), 1.0)
        rows[name] = {"reference_value_n": reference[name], "comparator_value_n": value, "difference_n": difference,
                      "relative_tolerance": RELATIVE_TOLERANCE, "status": "pass" if ok else "violation",
                      "scope": "static vertical string, no offset or current; independent math-only ledger"}
    return rows


def criteria_checks(spec, criteria, reference):
    rating, floor = criteria["tensioner_rating_n"], criteria["minimum_effective_tension_n"]
    values = [("top_tension_within_rating", spec["tensioners"]["total_vertical_tension_n"], rating, "<="),
              ("effective_tension_stress_joint_base", reference["stress_joint_base_n"], floor, ">"),
              ("effective_tension_edp_connector", reference["edp_bottom_n"], floor, ">")]
    release = spec.get("edp_release")
    if release is not None and release["anti_recoil_tension_n"] is not None:
        values.append(("anti_recoil_tension_within_rating", release["anti_recoil_tension_n"], rating, "<="))
    checks = {}
    for name, computed, limit, relation in values:
        margin = limit["value"] - computed if relation == "<=" else computed - limit["value"]
        ok = margin >= 0 if relation == "<=" else margin > 0
        checks[name] = {"criterion": {"name": name, "relation": relation, "limit_n": limit["value"],
                                      "basis": f"{limit['status']}: {limit['source']}"},
                        "computed_n": computed, "margin_n": margin, "status": "pass" if ok else "violation"}
    return checks


def _reference_model(spec, rating_n):
    """Translate only model rating exceedances into report criteria; preserve all other validation."""
    from pydantic import ValidationError
    from digitalmodel.drilling_riser.global_model.open_water import OpenWaterRiserSpec, TopTension

    tensioners = TopTension.model_validate(spec.get("tensioners"))
    if tensioners.rated_total_n is not None and tensioners.rated_total_n != rating_n:
        raise ValueError("spec.tensioners.rated_total_n must match criteria.tensioner_rating_n")
    try:
        return OpenWaterRiserSpec.model_validate(spec)
    except ValidationError as exc:
        errors = exc.errors()
        if (tensioners.rated_total_n is None or len(errors) != 1 or errors[0]["loc"] != ()
                or errors[0]["type"] != "value_error"
                or not re.fullmatch(r"Value error, (top tension|EDP release \(anti-recoil\) tension) "
                                    r".+ N exceeds the rated .+ N", errors[0]["msg"])):
            raise
        # The rating is evaluated below with its signed margin. Revalidate the full
        # spec without that reporting limit so geometry and field errors still raise.
        return OpenWaterRiserSpec.model_validate({
            **spec, "tensioners": tensioners.model_dump(exclude={"rated_total_n"})})


def build_result(document):
    """Tension reference from the code under test, its independent comparator and the criteria."""
    from digitalmodel.drilling_riser.global_model.open_water import tension_references

    validate_input(document)
    model = _reference_model(document["spec"], document["criteria"]["tensioner_rating_n"]["value"])
    spec = model.model_dump()  # numbers as validated (YAML reads 1.2e6 as a string; pydantic coerces it)
    ref = tension_references(model)
    chain = [{"group": group, **link} for group in ("upper", "riser", "stack") for link in ref[f"{group}_chain"]]
    reference = {k: v for k, v in ref.items() if not k.endswith("_chain")}
    return {"tier": "SCREEN", "slice": "tension-only first slice", "issue": 3945, "case_id": document["case_id"],
            "data_basis": document["data_basis"], "inputs": document, "tension_reference": reference,
            "effective_tension_chain": chain, "comparators": compare(reference, ledger(spec)),
            "criteria": criteria_checks(spec, document["criteria"], reference),
            "not_established": NOT_ESTABLISHED, "not_covered": list(NOT_COVERED)}


def _table(head, rows, caption):
    cells = "".join(f"<th>{html.escape(h)}</th>" for h in head)
    body = "".join("<tr>" + "".join(f"<td>{html.escape(str(c))}</td>" for c in r) + "</tr>\n" for r in rows)
    return f"<table>\n<tr>{cells}</tr>\n{body}</table>\n<p class=\"caption\">{html.escape(caption)}</p>\n"


def render_html(result, input_name):
    n = lambda v: "not evaluated" if v is None or v != v else format(v, ".6g")  # noqa: E731  (#5438)
    case = result["case_id"]
    input_argument = html.escape(shlex.quote(str(input_name)))
    parts = [f"<!DOCTYPE html>\n<html lang=\"en\">\n<head><meta charset=\"utf-8\"><title>C/WO riser {case}: "
             "tension slice</title></head>\n<body>\n",
             f"<h1>Open-water C/WO riser {html.escape(case)}: effective tension (first slice)</h1>\n",
             f"<p>Data basis: {html.escape(result['data_basis'])}. Tier: SCREEN. The values are static, vertical, "
             "without offset or current.</p>\n",
             _table(["Group", "Section", "Top z (m)", "Bottom z (m)", "Te top (N)", "Te bottom (N)"],
                    [(c["group"], c["name"], n(c["top_z_m"]), n(c["bottom_z_m"]), n(c["te_top_n"]),
                      n(c["te_bottom_n"])) for c in result["effective_tension_chain"]],
                    "Table 1: effective tension chain from tension_references, tension frame to wellhead datum."),
             _table(["Quantity", "Reference (N)", "Comparator (N)", "Difference (N)", "Status"],
                    [(k, n(c["reference_value_n"]), n(c["comparator_value_n"]), n(c["difference_n"]), c["status"])
                     for k, c in result["comparators"].items()],
                    f"Table 2: independent math-only ledger; relative tolerance {RELATIVE_TOLERANCE:g}."),
             _table(["Criterion", "Computed (N)", "Relation", "Limit (N)", "Margin (N)", "Basis", "Status"],
                    [(k, n(c["computed_n"]), c["criterion"]["relation"], n(c["criterion"]["limit_n"]),
                      n(c["margin_n"]), c["criterion"]["basis"], c["status"]) for k, c in result["criteria"].items()],
                    "Table 3: criteria; limits are caller inputs with their status and source."),
             "<p>The criterion rating is the single rating source; an optional spec rating must match it. "
             "The initial top tension and any explicit EDP anti-recoil command are checked against this rating. "
             "The command check does not establish the EDP release response.</p>\n",
             "<h2>Not established in this slice</h2>\n<ul>\n",
             *(f"<li>{html.escape(k)}: not established; missing evidence: {html.escape(v)}.</li>\n"
               for k, v in result["not_established"].items()),
             "</ul>\n<h2>Not covered</h2>\n<ul>\n",
             *(f"<li>{html.escape(t)}</li>\n" for t in result["not_covered"]),
             "</ul>\n<h2>Reproduce</h2>\n<pre>PYTHONPATH=src python scripts/riser_capability/"
             f"build_cwo_riser_worked_configurations.py --input {input_argument} --output-dir OUT\n"
             "PYTHONPATH=src python scripts/riser_capability/build_cwo_riser_worked_configurations.py "
             f"--input {input_argument} --output-dir OUT --check</pre>\n",
             "<h2>Run-it-yourself prompt</h2>\n<p>Run the builder on the input above, then recompute the effective "
             "tension at the stress-joint base and the EDP connector by hand from the section masses, bore contents "
             "and wetted displaced volumes; compare with Table 2 and state any difference with its criterion.</p>\n"
             "</body>\n</html>\n"]
    return "".join(parts)


def build_outputs(input_path):
    document = yaml.safe_load(Path(input_path).read_text(encoding="utf-8"))
    result = build_result(document)
    round_values = _scr_builder().round_values
    rounded = {key: value if key == "inputs" else round_values(value) for key, value in result.items()}
    stem = f"{result['case_id']}-tension-slice"
    return {Path(f"{stem}.json"): json.dumps(rounded, indent=2, sort_keys=True, allow_nan=False) + "\n",
            Path(f"{stem}.html"): render_html(result, str(input_path))}


def joint_ratio(model, config):
    """Hermite beam with imposed rotary translation and a fixed wellhead."""
    import numpy as np
    from scipy.linalg import solve
    from digitalmodel.drilling_riser.global_model.open_water import beam_model

    segments, rotary = beam_model(model, max_element_m=config["max_element_m"])
    size = 2 * (len(segments) + 1)
    stiffness = np.zeros((size, size))
    offset = model.environment.water_depth_m * config["offset_ratio"]
    spring = model.tensioners.total_vertical_tension_n / model.tensioners.anchor_height_m
    stiffness[0, 0] = spring
    z = model.tension_frame.z_m
    levels = [z]
    for i, segment in enumerate(segments):
        h = segment.length_m
        tension = (segment.te_top_n + segment.te_bottom_n) / 2
        block = slice(2*i, 2*i+4)
        # Three Gauss points integrate the quartic slope product exactly.
        for x, weight in zip((-math.sqrt(0.6), 0, math.sqrt(0.6)), (5/9, 8/9, 5/9)):
            u = (1+x)/2
            slope = np.array([6*u*(u-1)/h, 1-4*u+3*u*u, 6*u*(1-u)/h, 3*u*u-2*u])
            curvature = np.array([12*u-6, h*(6*u-4), 6-12*u, h*(6*u-2)]) / h**2
            stiffness[block, block] += weight*h/2 * (
                segment.ei_nm2 * np.outer(curvature, curvature) + tension*np.outer(slope, slope))
        levels.append(levels[-1]-h)
    disp = np.zeros(size)
    disp[2*rotary] = offset
    rhs = -stiffness @ disp
    rhs[0] += spring*offset
    free = np.delete(np.arange(size-2), 2*rotary)
    disp[free] = solve(stiffness[np.ix_(free, free)], rhs[free], assume_a="pos")
    peak = 0
    z = model.rotary_z_m
    for section in model.riser:
        bottom = z-section.length_m
        if section.name.startswith("Stress joint"):
            a, b = section.stress_id_m/2, section.stress_od_m/2
            for i, seg in enumerate(segments):
                if not bottom < (levels[i]+levels[i+1])/2 < z:
                    continue
                h = seg.length_m
                y, theta, v, phi = disp[2*i:2*i+4]
                for end, force in enumerate((seg.te_top_n, seg.te_bottom_n)):
                    k = ((12*end-6)*(y-v)/h + (6*end-4)*theta + (6*end-2)*phi)/h
                    elevation = levels[i+end]
                    pi = model.contents.pressure_pa + G*model.contents.density_kg_m3*(
                        model.contents.pressure_ref_z_m-elevation)
                    po = G*model.environment.water_density_kg_m3*max(0, -elevation)
                    # Subtract the Lame mean from all three principal stresses.
                    # Check both fibres. Equivalent stress increases with |axial|.
                    direct = abs(force)/(math.pi*(b*b-a*a))
                    for radius in (a, b):
                        bend = abs(k)*seg.ei_nm2*radius/(math.pi*(b**4-a**4)/4)
                        q = (pi-po)*a*a*b*b/((b*b-a*a)*radius**2)
                        peak = max(peak, math.hypot(direct+bend, math.sqrt(3)*q))
        z = bottom
    if peak <= 0:
        raise ValueError("no stress joint evaluated")
    return peak / (config["yield_pa"] * config["allowable_ratio"])


def depth_case(doc):
    from copy import deepcopy
    from digitalmodel.drilling_riser.global_model.hand_checks import wkb_string_periods
    from digitalmodel.drilling_riser.global_model import open_water as ow

    cfg = doc["screen"]
    ref = build_result(doc)
    rating = doc["criteria"]["tensioner_rating_n"]["value"]
    model = _reference_model(doc["spec"], rating)
    chain = ref["tension_reference"]
    release = ow.release_reference(model)
    time = cfg["release_time_s"]
    z, v = release["z"](time), release["v"](time)
    mass, force, k = release["mass_kg"], release["net_force_n"], release["k_w_n_m"]
    energy = mass*v*v/2
    motion = dict(time_s=time, momentum_Ns=mass*v, kinetic_J=energy,
                  energy_residual_J=energy+k*z*z/2-force*z, displacement_m=z)
    step = cfg["max_element_m"]
    beam = ow.reference_periods(model, 5, max_element_m=step)
    string = wkb_string_periods(ow.beam_model(model, max_element_m=step)[0], 5)
    base = joint_ratio(model, cfg)
    trials = []
    for factor in cfg["tension_multipliers"]:
        trial = deepcopy(doc["spec"])
        trial["tensioners"]["total_vertical_tension_n"] *= factor
        changed = _reference_model(trial, rating)
        ratio = joint_ratio(changed, cfg)
        tension = ow.tension_references(changed)
        applied = changed.tensioners.total_vertical_tension_n
        trials.append(dict(top_N=applied, ratio=ratio, change_pct=100*(ratio/base-1),
                           rating_margin_N=rating-applied, stress_margin=1-ratio,
                           joint_N=tension["stress_joint_base_n"], edp_N=tension["edp_bottom_n"]))
    data = dict(depth_m=model.environment.water_depth_m, criteria=ref["criteria"],
                tension={key: val for key, val in chain.items() if key.endswith("_n")},
                comparators=ref["comparators"], release=motion, beam_s=beam, string_s=string,
                trials=trials)
    rounded = _scr_builder().round_values(data)
    rounded["tension"] = {key: round(value, 4) for key, value in data["tension"].items()}
    # Three decimals: the 2000 m beam period 35.65595 s flips at four with BLAS noise of 5e-8 s.
    rounded["beam_s"] = [round(value, 3) for value in beam]
    rounded["string_s"] = [round(value, 3) for value in string]
    rounded["release"]["energy_residual_J"] = round(motion["energy_residual_J"], 6) + 0.0
    return rounded


def depth_outputs():
    root = HERE.parents[1]
    files = {}
    cases = []
    lines = ["# Open-water completion riser", "",
             "Check positive stress-joint and EDP tension, the 3500 kN frame rating and "
             "joint stress below the assumed 0.67 times 450 MPa. Limits are illustrative. "
             "ISO 13628-7 and API RP 17G identify the method family only. "
             "The YAML inputs adapt the generic open-water test fixture.", "",
             "The static Hermite beam has a fixed wellhead and 2% rotary offset. "
             "Pressure, effective tension and curvature give the larger bore or outer "
             "fibre von Mises stress. Independent offset stress verification is not established. "
             "The JSON includes the independent weight ledger and the release work balance. "
             "The WKB string omits bending and support details. Differences from the beam "
             "are diagnostics with no assumed tolerance.", ""]
    for i, depth in enumerate((500, 1000, 2000), 1):
        name = f"cwo-{depth}m"
        path = root / "examples/workflows/riser-worked-configurations" / (name+".yml")
        r = depth_case(yaml.safe_load(path.read_text(encoding="utf8")))
        cases.append(r)
        svg = Path("figures") / (name+".svg")
        labels = ["Tension frame", "Rotary", f"Riser joints ({depth} m water)", "Stress joint",
                  "EDP", "LRP", "Tree", "Wellhead"]
        files[svg] = ('<svg xmlns="http://www.w3.org/2000/svg" width="360" height="265" viewBox="0 0 360 265">'
                      '<path d="M45 18V242" stroke="currentColor"/>' +
                      "".join(f'<rect x="31" y="{10+j*32}" width="28" height="16" stroke="currentColor" fill="none"/>'
                              f'<text x="80" y="{23+j*32}" fill="currentColor">{label}</text>'
                              for j, label in enumerate(labels)) + "</svg>\n")
        lines.extend([f"## {depth} m water depth", "", f"![Stack, schematic]({svg.as_posix()})", "",
                      "| Top kN | Joint kN | EDP kN | Stress ratio | Change % |",
                      "|---:|---:|---:|---:|---:|"])
        for trial in r["trials"]:
            lines.append(f"| {trial['top_N']/1000:.1f} | {trial['joint_N']/1000:.1f} | "
                         f"{trial['edp_N']/1000:.1f} | {trial['ratio']:.4f} | {trial['change_pct']:+.2f} |")
        failed = sum(t["stress_margin"] < 0 for t in r["trials"])
        lines.extend(["", f"Table {2*i-1}. Tension sensitivity relative to the middle row.", "",
                      f"{failed} of the three settings exceed the assumed joint limit.", "",
                      "| Mode | Beam s | String s |", "|---:|---:|---:|"])
        for n, (beam, string) in enumerate(zip(r["beam_s"], r["string_s"]), 1):
            lines.append(f"| {n} | {beam:.3f} | {string:.3f} |")
        motion = r["release"]
        lines.extend(["", f"Table {2*i}. Period comparison at the base tension.", "",
                      f"Rigid EDP release at {motion['time_s']} s gives momentum "
                      f"{motion['momentum_Ns']} N s and kinetic energy {motion['kinetic_J']} J.", ""])
    lines.extend(["Dynamic response, weak-link sizing and a landing string inside a drilling riser "
                  "are not covered.", "", "## Reproduce", "", "```sh", "export PYTHONPATH=src",
                  "python scripts/riser_capability/build_cwo_riser_worked_configurations.py --check",
                  "python -m pytest tests/riser_capability/test_cwo_riser_worked_configurations.py -q",
                  "```", "", "## Run-it-yourself prompt", "",
                  "Reduce the frame rating and rebuild without --check. Compare rating margins with the joint ratios."])
    files[Path("cwo-results.json")] = json.dumps(cases, indent=2, allow_nan=False) + "\n"
    files[Path("cwo-worked-configurations.md")] = "\n".join(lines) + "\n"
    return files



def main(argv):
    args = list(argv)
    check = "--check" in args
    args = [a for a in args if a != "--check"]
    if not args:
        root = HERE.parents[1] / "docs/domains/risers/worked-configurations"
        return _scr_builder().write_or_check(depth_outputs(), root=root, check=check)
    if len(args) != 4 or args[0] != "--input" or args[2] != "--output-dir":
        print("usage: build_cwo_riser_worked_configurations.py --input CASE.yml --output-dir DIR [--check]\n"
              "Omit both paths for the three worked depth cases.",
              file=sys.stderr)
        return 2
    return _scr_builder().write_or_check(build_outputs(args[1]), root=Path(args[3]), check=check)


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
