# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the marine_ops/marine_engineering module report (#7849) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/marine_ops/marine_engineering"
SCREEN = "mooring_analysis/spread_mooring_screen"
CATENARY = "src/digitalmodel/marine_ops/marine_analysis/catenary/multi_segment.py"
CALM = "calm_buoy_fatigue"
CURVES = "src/digitalmodel/mooring_fatigue/curves.py"
OCIMF = "environmental_loading/ocimf"
ENV_TESTS = "tests/marine_ops/marine_engineering/environmental_loading"
BENCH = "benchmarks/moored_vessel_loads"
CASES = {"H7": "ocimf-total-wind-45-current-90", "H8": "ocimf-current-45deg-1p5ms-default-areas"}
TABLE = "ocimf_linear_table.csv"
ENV_REPORT_TEST = "tests/reporting/test_marine_engineering_environmental_7849.py"
SPEC = kit.ReportSpec(
    slug="marine_engineering",
    title="Marine engineering module analysis",
    subtitle=("Spread-mooring screen (quasi-static offset and line tensions, intact and one line lost), "
              "CALM buoy mooring fatigue and environmental loading (wind, current and yaw moment)"),
    package=PACKAGE,
    reviewed_revision="fcba79c8563fac883084e2cec94f98845159c08c",
    builder="scripts/reports/build_marine_engineering_module_report.py",
    report_test="tests/reporting/test_marine_engineering_module_report.py",
    sources=[f"{PACKAGE}/__init__.py", f"{PACKAGE}/mooring_analysis/__init__.py", f"{PACKAGE}/{SCREEN}.py",
             CATENARY, "src/digitalmodel/common/validate.py",
             "tests/marine_ops/marine_engineering/test_spread_mooring_screen.py",
             "tests/marine_ops/marine_engineering/test_spread_independent.py",
             "tests/marine_ops/marine_engineering/test_spread_pattern_check_7849.py",
             f"{PACKAGE}/{CALM}.py", CURVES,
             "tests/marine_ops/marine_engineering/test_calm_buoy_fatigue.py",
             "tests/marine_ops/marine_engineering/test_calm_buoy_fatigue_inputs_7849.py",
             f"{PACKAGE}/environmental_loading/__init__.py", f"{PACKAGE}/{OCIMF}.py",
             f"{BENCH}/cases.yaml", f"{BENCH}/{TABLE}",
             f"{ENV_TESTS}/test_ocimf_inputs_7849.py", f"{ENV_TESTS}/test_ocimf_lookup_inputs_7849.py",
             f"{ENV_TESTS}/test_current_surge_area_5973.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7849: API inventory of the spread-mooring screen, a synthetic "
              "four-line chain spread worked by hand (intact and the windward line lost), open findings "
              "F1 (no check that the offset stays inside the anchor pattern) and F2 (other sub-packages "
              "outside the report)."},
             {"revision": "B", "date": "2026-12-25", "change":
              "F1 fixed: the screen reports the zero-offset pretension resultant (pattern_check) and, per "
              "case, the lines whose fairlead has passed its anchor, each with a warning. No reported value "
              "for the balanced spread changes. F2 stays open."},
             {"revision": "C", "date": "2026-12-25", "change":
              "Rebinds the reviewed source revision to main commit 3dc49777 (the merge of #7952), which "
              "holds the bound bytes. Revision B named a21ee9dc, where the spread-mooring screen still had "
              "its revision A bytes. No reported value changes. F2 stays open."},
             {"revision": "D", "date": "2026-12-26", "change":
              "Adds calm_buoy_fatigue: a synthetic constant-amplitude tension history on 84 mm studless "
              "chain worked by hand (H6), and probes of the input refusals F3 to F5 fixed by #8289. "
              "Rebinds the reviewed source revision to main commit 8ba70444. No spread-mooring value "
              "changes. F2 stays open for the other sub-packages."},
             {"revision": "E", "date": "2026-12-26", "change":
              "Corrects the CALM input label. Both lines start at their minimum of 1000 kN. "
              "The cycle means are 1100 kN for L1 and 1050 kN for L2. Damage is unchanged."},
             {"revision": "F", "date": "2026-12-26", "change":
              "Rebinds the reviewed source revision to main commit 336cbacf (the merge of #8840), "
              "which holds every bound source byte. The previous revision named 019a6d2c, a commit "
              "of #8632 that its squash merge left off main. No reported value changes. F2 stays open."},
             {"revision": "G", "date": "2026-12-27", "change":
              "Binds the CALM fatigue input checks of #8848: cycle ranges and counts that are NaN, infinite, "
              "negative, boolean, complex, masked or a date or time are refused, and so is a NumPy boolean "
              "area. Rebinds the reviewed "
              "source revision to 63d50dde, the #8848 branch commit that holds every bound source byte; "
              "a rebind to the squash commit follows the merge. No reported value changes. F2 stays open."},
             {"revision": "H", "date": "2026-12-27", "change":
              "Rebinds the reviewed source revision to main commit 6fb22c38 (the squash merge of #8848), "
              "which holds every bound source byte. Revision G named 63d50dde, a #8848 branch commit "
              "that the squash merge left off main. No reported value changes. F2 stays open."},
             {"revision": "I", "date": "2026-12-27", "change":
              "The fatigue life report rejects negative and nonfinite damage. Only zero damage gives infinite life in the worked model."},
             {"revision": "J", "date": "2026-12-30", "change":
              "Revision I named a branch commit that the squash merge of #9266 left off main. "
              "The reviewed revision is now main commit fcba79c8, which holds every bound source. "
              "The calculated results are unchanged."},
             {"revision": "K", "date": "2026-12-31", "change":
              "Checks all four lines, the minimum safety factors, stiffness and the unrounded force balance "
              "in a separate test file, so the bound report test keeps the bytes main commit fcba79c8 holds. "
              "Corrects the grounded-line reference and the stated H3 tolerance. Rounding once changes the last "
              "digits of the displayed L3 tension and stiffness. results.json keeps 10 significant digits of the "
              "solver results, so a rebuild is byte-identical across platforms."},
             {"revision": "L", "date": "2026-12-31", "change":
              "Adds environmental_loading. H7 checks separate wind and current lookups and H8 checks "
              "current reference areas after #6099. Covers F6, F8 and F9. Its checks sit in a separate test file, so the "
              "bound report test keeps the bytes main commit fcba79c8 holds. F7 and F2 remain open. Spread and fatigue results are unchanged."}],
    readme_intro=("inventories the spread-mooring screen of\n"
                  "`src/digitalmodel/marine_ops/marine_engineering` (quasi-static offset and line\n"
                  "tensions, intact and one line lost), works a synthetic four-line chain spread\n"
                  "against an independent closed-form catenary, records F1 (fixed in revision B)\n"
                  "and open finding F2. Revision D adds `calm_buoy_fatigue`: a synthetic\n"
                  "constant-amplitude tension history worked by hand and the F3 to F5 refusals.\n"
                  "Revision L adds `environmental_loading` with two hand checks against the public\n"
                  "synthetic moored-vessel benchmark. H7 sums loads at different headings and\n"
                  "H8 checks the current reference area. Both supply wind areas explicitly.\n"
                  "The other sub-packages are outside this revision. Code conformance and dynamic\n"
                  "response are `NOT_EVALUATED`. The table and JSON each round the original\n"
                  "solver results once. Spread-mooring solver results are stored at 10\n"
                  "significant digits, so a rebuild is byte-identical across platforms; the\n"
                  "CALM results keep 13. Section 6 gives the tolerances for comparison with\n"
                  "the hand calculations."),
)
DEPTH, LENGTH, W, R, PRE, LOAD = 200.0, 1000.0, 1500.0, 30.0, 1.0e6, 4.0e5
# CALM buoy fatigue (synthetic): ten full cycles in 100 s, ranges 200 and 100 kN.
CALM_CURVE, CALM_D_MM, CALM_LIFE_Y, CALM_SF = "DNVGL-OS-E301:studless_chain", 84.0, 20.0, 3.0
CALM_MIN_KN, CALM_RANGES_KN, CALM_STEP_S, CALM_POINTS = 1000.0, {"L1": 200.0, "L2": 100.0}, 5.0, 21


def spread(azimuths=(0.0, 90.0, 180.0, 270.0)):
    """Return the synthetic spread for four finite real azimuths in degrees."""
    import math

    from digitalmodel.common import validate

    azimuths = validate.finite_values("azimuths", azimuths)
    if azimuths.shape != (4,):
        raise ValueError("azimuths must contain four angles in degrees")
    lines = [{"name": f"L{i + 1}",
              "fairlead": [R * math.cos(math.radians(az)), R * math.sin(math.radians(az)), -10.0],
              "segments": [{"name": "chain", "length": LENGTH, "weight_per_length": W, "ea": 1e15,
                            "mbl": 8.0e6}],
              "pretension": PRE} for i, az in enumerate(azimuths)]
    return {"water_depth": DEPTH, "lines": lines, "load": {"magnitude": LOAD, "heading_deg": 0.0}}


def calm_history_csv():
    """Time (s) and two line tensions (kN): minimum, minimum + range, minimum, ... over 100 s."""
    rows = ["Time (s)," + ",".join(f"{name} Effective Tension (kN)" for name in CALM_RANGES_KN)]
    for k in range(CALM_POINTS):
        rows.append(",".join([repr(CALM_STEP_S * k)] + [
            repr(CALM_MIN_KN + (rng if k % 2 else 0.0)) for rng in CALM_RANGES_KN.values()]))
    return "\n".join(rows) + "\n"


def calm(scratch):
    """Run the public CALM buoy fatigue route on the synthetic history, and probe F3 to F5."""
    import io

    import numpy as np

    from digitalmodel.marine_ops.marine_engineering import calm_buoy_fatigue as cbf
    from digitalmodel.mooring_fatigue.curves import MOORING_CURVES

    result = cbf.compute_fatigue_life(
        io.StringIO(calm_history_csv()), CALM_CURVE, design_life_years=CALM_LIFE_Y,
        nominal_diameter_mm=CALM_D_MM, inspection_interval_safety_factor=CALM_SF)
    curve = MOORING_CURVES[CALM_CURVE]
    area = cbf.nominal_area_mm2(curve, CALM_D_MM)
    ranges, counts = cbf.RainflowFatigue().count_cycles(
        np.array([CALM_MIN_KN + (200.0 if k % 2 else 0.0) for k in range(CALM_POINTS)]))

    def refused(call):
        try:
            call()
        except ValueError:
            return "ValueError"
        return "returned a value"

    miner = cbf.MinersRuleDamage(cbf.SNcurve("probe", 1.0e10, 3.0))
    refusals = {
        "history_damage_negative_area": refused(lambda: cbf.history_damage(curve, -1.0, [200.0], [1.0])),
        "history_damage_nan_area": refused(lambda: cbf.history_damage(curve, float("nan"), [200.0], [1.0])),
        "history_damage_unpaired_counts": refused(
            lambda: cbf.history_damage(curve, area, [200.0, 100.0], [1.0])),
        "miner_nan_cycles": refused(lambda: miner.compute([10.0], [float("nan")])),
        "miner_negative_cycles": refused(lambda: miner.compute([10.0], [-1.0])),
        "sn_curve_nan_range": refused(lambda: cbf.CHAIN_SN_SEAWATER.cycles_to_failure(float("nan"))),
        "legacy_unsourced_curve": refused(lambda: cbf.compute_fatigue_life(
            io.StringIO(calm_history_csv()), cbf.CHAIN_SN_SEAWATER, design_life_years=CALM_LIFE_Y,
            nominal_diameter_mm=CALM_D_MM, inspection_interval_safety_factor=CALM_SF)),
    }
    basis = next(iter(result.values())).basis
    return {
        "inputs": {"curve": CALM_CURVE, "nominal_diameter_mm": CALM_D_MM,
                   "design_life_years": CALM_LIFE_Y, "inspection_interval_safety_factor": CALM_SF,
                   "minimum_tension_kN": CALM_MIN_KN, "tension_ranges_kN": dict(CALM_RANGES_KN),
                   "time_step_s": CALM_STEP_S, "points": CALM_POINTS},
        "curve_intercept": curve.intercept,
        "curve_m": curve.m,
        "curve_basis": f"{curve.standard} ({curve.edition}) {curve.clause}",
        "nominal_area_mm2": area,
        "nominal_area_clause": basis["nominal_area_clause"],
        "history_duration_s": basis["history_duration_s"],
        "rainflow_L1": {"ranges_kN": [float(v) for v in ranges], "counts": [float(v) for v in counts]},
        "lines": {name: {"stress_range_MPa": CALM_RANGES_KN[name] * 1000.0 / area,
                         "damage": row.damage,
                         "fatigue_life_years": row.fatigue_life_years,
                         "inspection_interval_years": row.inspection_interval_years,
                         "design_life_exceeded": row.design_life_exceeded}
                  for name, row in result.items()},
        "refusals": refusals,
    }


def environmental_case(db, inputs):
    """Restrict the examples to the synthetic grid. Never fold or clamp a query."""
    import warnings
    from dataclasses import asdict

    from digitalmodel.common import validate
    from digitalmodel.marine_ops.marine_engineering import environmental_loading as env

    if inputs["table"] != TABLE:
        raise ValueError("Expected the synthetic benchmark table")
    try:
        for name in ("frontal_area_wind", "lateral_area_wind"):
            validate.positive(name, inputs.get(name))  # no assumed freeboard
        for name in ("wind_direction", "current_direction"):
            validate.in_range(name, inputs[name], db.headings.min(), db.headings.max())
        displacement = validate.in_range(
            "displacement", inputs["displacement"], db.displacements.min(), db.displacements.max())
    except TypeError as exc:
        raise ValueError(str(exc)) from None

    geometry = env.VesselGeometry(**{k: inputs[k] for k in (
        "loa", "beam", "draft", "frontal_area_wind", "lateral_area_wind")})
    conditions = env.EnvironmentalConditions(**{k: inputs[k] for k in (
        "wind_speed", "wind_direction", "current_speed", "current_direction", "air_density", "water_density")})
    # The library can warn and substitute zero on interpolation failure.
    with warnings.catch_warnings():
        warnings.simplefilter("error", UserWarning)
        loads = env.EnvironmentalForces(db).calculate_total_forces(conditions, geometry, displacement)
    if loads.current_coefficients is None:
        raise ValueError("Missing current_coefficients")
    if (loads.coefficients.heading != conditions.wind_direction
            or loads.current_coefficients.heading != conditions.current_direction):
        raise ValueError("Coefficient heading does not match the load direction")
    return kit.canonical({"displacement_t": displacement, **asdict(loads)})


def environmental_loading():
    """Run H7 and H8 with the public benchmark inputs and probe the F6/F8 checks."""
    import math
    import warnings

    import yaml

    from digitalmodel.common import validate
    from digitalmodel.marine_ops.marine_engineering import environmental_loading as env

    directory = kit.ROOT / BENCH
    cases = yaml.safe_load((directory / "cases.yaml").read_text(encoding="utf-8"))["cases"]
    with warnings.catch_warnings():
        warnings.simplefilter("error", UserWarning)
        db = env.OCIMFDatabase(directory / TABLE)
    results = {}
    for label, case_id in CASES.items():
        (case,) = (row for row in cases if row["id"] == case_id)
        result = environmental_case(db, case["inputs"])
        keys = ("total_fy",) if label == "H7" else ("current_fx", "current_fy")
        for key in keys:
            expected = validate.finite(key, case["expected"][key])
            if not math.isclose(result[key], expected, rel_tol=1e-9, abs_tol=1e-6):
                raise ValueError(f"{case_id} disagrees with benchmark for {key}")
        results[label] = {"case": case_id, **result}

    refusals = {}
    for field, call in (
        ("wind_speed", lambda: env.EnvironmentalConditions(-1, 45, 1, 90)),
        ("draft", lambda: env.VesselGeometry(320, 58, None)),
        ("heading", lambda: db.get_coefficients(math.nan, 150000)),
        ("displacement", lambda: db.get_coefficients(45, True)),
        ("current_speed", lambda: env.EnvironmentalConditions(30, 45, "1", 90)),
    ):
        try:
            call()
        except ValueError as exc:
            if field not in str(exc):
                raise
            refusals[field] = "ValueError"
        else:
            raise ValueError(f"Invalid {field} accepted")
    results["refusals"] = refusals
    return results


def calculate(scratch):
    """Run the spread, fatigue and environmental cases with a scratch directory outside the checkout.

    Keep full precision. The four intact horizontal tensions must be nonnegative
    and the resultant of the line forces and applied load at most 0.001 N.
    """
    kit.check_scratch(scratch)
    import math

    from digitalmodel.common import validate
    from digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen import screen

    zero = spread()
    zero["load"]["magnitude"] = 0.0
    base = screen(spread())
    intact = base["intact"]
    names = ["L1", "L2", "L3", "L4"]
    if sorted(r["line"] for r in intact["lines"]) != names or sorted(base["anchors"]) != names:
        raise ValueError("intact lines and anchors must each contain L1 to L4 exactly once")
    lines = {row["line"]: row for row in intact["lines"]}
    dx = validate.finite("offset_x_m", intact["offset_x_m"])
    dy = validate.finite("offset_y_m", intact["offset_y_m"])
    residual = [LOAD, 0.0]
    for index, name in enumerate(names):
        ax, ay = validate.finite_values(name, base["anchors"][name])
        az = math.radians(90.0 * index)
        fx = R * math.cos(az) + dx
        fy = R * math.sin(az) + dy
        span = math.hypot(ax - fx, ay - fy)
        h = validate.non_negative(f"{name}.horizontal_tension_N", lines[name].get("horizontal_tension_N"))
        residual[0] += h * (ax - fx) / span
        residual[1] += h * (ay - fy) / span
    norm = validate.in_range("force_polygon_residual_N", math.hypot(*residual), 0, 0.001)
    lost = next(c for c in base["line_removed"] if c["removed_line"] == "L3")
    one_sided = screen(spread((0.0, 10.0, 20.0, 30.0)))
    out = {
        "zero_load_horizontal_tension_N": [r["horizontal_tension_N"] for r in screen(zero)["intact"]["lines"]],
        "anchor_radius_m": math.hypot(*base["anchors"]["L1"]),
        "intact": {
            "offset_x_m": dx,
            "offset_y_m": dy,
            "L3_fairlead_tension_N": lines["L3"]["fairlead_tension_N"],
            "min_safety_factor": intact["min_safety_factor"],
            "governing_line": intact["governing_line"],
            "stiffness_along_load_N_per_m": base["intact_stiffness_along_load_N_per_m"],
            "lines": [{"line": r["line"], "T": r["fairlead_tension_N"], "H": r["horizontal_tension_N"],
                       "grounded": r["grounded_length_m"]} for r in intact["lines"]],
        },
        "force_polygon_residual_N": norm,
        "worst_line_to_lose": base["worst_line_to_lose"],
        "worst_case_min_safety_factor": base["worst_case_min_safety_factor"],
        "l3_removed_offset_x_m": lost["offset_x_m"],
        "l3_removed_L1_slack": next(r["slack"] for r in lost["lines"] if r["line"] == "L1"),
        "f1_one_sided_offset_m": one_sided["intact"]["offset_m"],
        "f1_one_sided_anchor_radius_m": max(math.hypot(*a) for a in one_sided["anchors"].values()),
        "f1_one_sided_min_safety_factor": one_sided["intact"]["min_safety_factor"],
        "f1_one_sided_zero_load_residual_N": one_sided["pattern_check"]["zero_load_residual_N"],
        "f1_one_sided_balanced": one_sided["pattern_check"]["balanced"],
        "f1_one_sided_intact_lines_past_anchor": one_sided["intact"]["lines_past_anchor"],
        "f1_one_sided_warning_count": len(one_sided["warnings"]),
        "balanced_warnings": base["warnings"],
        "balanced_zero_load_residual_N": validate.in_range(
            "balanced_zero_load_residual_N", base["pattern_check"]["zero_load_residual_N"], 0, 0.001),
        "calm_buoy_fatigue": calm(scratch),
        "environmental_loading": environmental_loading(),
    }
    return {"inputs": spread(), **out}


def sections(data):
    """Render a synthetic calculation with finite SI and CALM results.

    Offsets may be signed. Lengths, forces, stiffness, cycle data and fatigue
    results are nonnegative. Radii, safety factors and curve constants are positive.
    The H7 and H8 wind, current and total loads are finite real signed values (N, N·m).
    """
    from digitalmodel.common import validate

    data = data.copy()
    i = data["intact"].copy()
    c = data["calm_buoy_fatigue"].copy()
    l1, l2 = c["lines"]["L1"].copy(), c["lines"]["L2"].copy()
    zero = validate.non_negative_values("zero_load_horizontal_tension_N", data["zero_load_horizontal_tension_N"])
    if zero.shape != (4,):
        raise ValueError("zero_load_horizontal_tension_N must contain four readings")
    for field in ("T", "H", "grounded"):
        validate.non_negative_values(field, [row.get(field) for row in i["lines"]])
    for field in ("anchor_radius_m", "worst_case_min_safety_factor", "f1_one_sided_anchor_radius_m",
                  "f1_one_sided_min_safety_factor"):
        data[field] = validate.positive(field, data[field])
    for field in ("force_polygon_residual_N", "balanced_zero_load_residual_N"):
        data[field] = validate.in_range(field, data[field], 0, 0.001)
    for field in ("f1_one_sided_offset_m", "f1_one_sided_zero_load_residual_N"):
        data[field] = validate.non_negative(field, data[field])
    validate.non_negative("f1_one_sided_warning_count", data["f1_one_sided_warning_count"])
    data["l3_removed_offset_x_m"] = validate.finite("l3_removed_offset_x_m", data["l3_removed_offset_x_m"])
    for field in ("offset_x_m", "offset_y_m"):
        i[field] = validate.finite(field, i[field])
    i["min_safety_factor"] = validate.positive("min_safety_factor", i["min_safety_factor"])
    for field in ("L3_fairlead_tension_N", "stiffness_along_load_N_per_m"):
        i[field] = validate.non_negative(field, i[field])
    for field in ("curve_intercept", "curve_m", "nominal_area_mm2"):
        c[field] = validate.positive(field, c[field])
    c["rainflow_L1"] = {key: validate.non_negative_values(key, c["rainflow_L1"][key]).tolist()
                        for key in ("ranges_kN", "counts")}
    for line in (l1, l2):
        for field in ("stress_range_MPa", "damage", "fatigue_life_years", "inspection_interval_years"):
            line[field] = validate.non_negative(field, line[field])
    env = {label: dict(data["environmental_loading"][label]) for label in ("H7", "H8")}
    for label, case in env.items():
        for load in ("wind", "current", "total"):
            for key in ("fx", "fy", "mz"):
                name = f"{label}.{load}_{key}"
                case[f"{load}_{key}"] = validate.finite(name, case[f"{load}_{key}"])
    h7, h8 = env["H7"], env["H8"]
    x0 = data["anchor_radius_m"] - R
    numbers = kit.number_rows([
        ("Horizontal tension at zero load, each line", float(zero[0]), "N", "[M, H1]"),
        ("Anchor radius from the platform centre", data["anchor_radius_m"], "m", "[M, H1]"),
        ("Intact offset along the load", i["offset_x_m"], "m", "[S, H2]"),
        ("Intact fairlead tension, line L3", i["L3_fairlead_tension_N"], "N", "[S, H2]"),
        ("Intact smallest safety factor (MBL/T)", i["min_safety_factor"], "dimensionless", "[S, H2]"),
        ("Intact stiffness along the load", i["stiffness_along_load_N_per_m"], "N/m", "[S, H2]"),
        ("Force polygon residual, to 0.001 N", data["force_polygon_residual_N"], "N", "[H3]"),
        ("Offset with L3 lost", data["l3_removed_offset_x_m"], "m", "[S, H4]"),
        ("Smallest safety factor with L3 lost", data["worst_case_min_safety_factor"], "dimensionless", "[S, H4]"),
        ("F1: one-sided spread offset / anchor radius", f"{data['f1_one_sided_offset_m']:.3f} / {data['f1_one_sided_anchor_radius_m']:.3f}", "m", "[F1]"),
        ("F1: one-sided spread zero-offset pretension resultant", data["f1_one_sided_zero_load_residual_N"], "N", "[F1, H5]"),
        ("CALM: nominal area, 84 mm chain (two bars)", c["nominal_area_mm2"], "mm²", "[C, H6]"),
        ("CALM: stress range, line L1", l1["stress_range_MPa"], "MPa", "[C, H6]"),
        ("CALM: design-life damage, line L1", l1["damage"], "dimensionless", "[C, H6]"),
        ("CALM: fatigue life, line L1", l1["fatigue_life_years"], "years", "[C, H6]"),
        ("CALM: design-life damage, line L2", l2["damage"], "dimensionless", "[C, H6]"),
        ("CALM: fatigue life, line L2", l2["fatigue_life_years"], "years", "[C, H6]"),
        ("CALM: inspection interval, line L2 (caller divisor 3)", l2["inspection_interval_years"], "years", "[C, H6]"),
    ])
    numbers += kit.number_rows([
        (f"{label} {load} {quantity}", env[label][f"{load}_{key}"], unit, f"[E, B, {label}]")
        for label, loads in (("H7", ("wind", "current", "total")), ("H8", ("current",)))
        for load in loads
        for key, quantity, unit in (("fx", "surge", "N"), ("fy", "sway", "N"), ("mz", "yaw moment", "N·m"))
    ])
    inventory = kit.inventory(PACKAGE, [
        (SCREEN, "water depth (m), lines (fairlead m, segments m, N/m, N), pretension (N), load (N, deg) → offsets (m), tensions (N), safety factors, stiffness (N/m)"),
        (CALM, "tension history (Time (s), line tensions (kN)) or scatter diagram, E301 stress-range curve, nominal diameter (mm), design life (years), inspection divisor → damage, fatigue life (years), inspection interval (years)"),
        (OCIMF, "synthetic CSV, displacement (t), headings (°), speeds (m/s), densities (kg/m³), vessel "
         "dimensions (m) and areas (m²) → signed coefficients, surge and sway forces (N), yaw moment (N·m)"),
    ])
    return [
        "<p>Use the environmental loads to check arithmetic only. Wind and current together give "
        f"{h7['total_fy']:,.1f} N of sway [H7]. Current alone at a different heading and speed gives "
        f"{h8['current_fx']:,.0f} N of surge [H8]. Design limits and margins are NOT_EVALUATED. "
        "Vessel coefficients and the port-side sign convention are not established. "
        "Screening result. Verify with a qualified engineer before use.</p>"
        f"<p>The spread-mooring screen of <code>marine_ops/marine_engineering</code> agrees within the section 6 tolerances with an independent inextensible catenary for a synthetic four-line chain spread in 200 m of water. A pretension of 1 000 000 N gives H0 = 715 000 N and anchors at {data['anchor_radius_m']:.3f} m [H1]. A 400 000 N load along +x moves the platform {i['offset_x_m']:.3f} m, and the line anchored on the far side carries {i['L3_fairlead_tension_N']:.0f} N [H2]. The line forces close on the load to within 0.001 N, and each T − H agrees with w h to relative tolerance 1e-6 [H3]. Losing that line (L3, found as the worst of the four by the screen) gives a quasi-static offset of {data['l3_removed_offset_x_m']:.3f} m with the opposite line slack and a smallest safety factor of {data['worst_case_min_safety_factor']:.3f} on MBL [H4]. F1 is fixed in revision B: a one-sided spread that returns an offset of {data['f1_one_sided_offset_m']:.3f} m, beyond its own {data['f1_one_sided_anchor_radius_m']:.3f} m anchor radius, now carries a zero-offset imbalance of {data['f1_one_sided_zero_load_residual_N']:.3f} N and a passed-anchor warning; the balanced spread carries none. Revision D adds the CALM buoy mooring fatigue route: ten 200 kN cycles in 100 s on 84 mm studless chain, repeated for 20 years, give a stress range of {l1['stress_range_MPa']:.3f} MPa and a design-life damage of {l1['damage']:.3f} (fatigue life {l1['fatigue_life_years']:.3f} years) against the hand value [H6]; halving the range divides the damage by 8, as m = 3 requires. The input refusals F3 to F5 (fixed by #8289) hold on every probe. Open finding F2: the other sub-packages are not covered. Code conformance and transient overshoot are NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package holds the spread-mooring screen (the engine of the Deckhand mooring line-loss tool), a CALM buoy fatigue module, OCIMF environmental loading, hydrodynamic coefficient parsing and plotting, an FPSO mooring workflow, a component database and visualisation helpers. The report covers the spread-mooring screen, the CALM tension history and, in revision L, the <code>environmental_loading</code> CSV lookup and force methods. Plotting and sample generation are inventoried only. The screen's line law, the elastic multi-segment catenary, lives in <code>marine_analysis/catenary</code>, and the fatigue route's S-N curves live in <code>mooring_fatigue/curves</code>; both are bound as sources. The other sub-packages are follow-ups (F2).</p>{inventory}",
        "<p>All inputs are synthetic. At the finite chain stiffness EA = 1e15 N, the inextensible solution is an approximation to the elastic screen.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Water depth", "200 m; fairleads at z = −10 m, so rise h = 190 m", "Synthetic"),
            ("Lines", "Four, azimuths 0°, 90°, 180°, 270°, fairleads at radius 30 m", "Synthetic"),
            ("Line make-up", "One chain segment, 1000 m, submerged weight 1500 N/m, EA 1e15 N, MBL 8 000 000 N", "Synthetic"),
            ("Pretension", "1 000 000 N fairlead tension at zero offset", "Synthetic"),
            ("Load", "400 000 N, heading 0° (along +x)", "Synthetic"),
        ], "Table 3.1. Synthetic inputs, spread-mooring screen.")
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Tension history", "21 points at 5 s steps (100 s): 1000 kN, then 1000 kN plus the range, alternately; range 200 kN on L1 and 100 kN on L2", "Synthetic"),
            ("Line", "Studless chain, nominal diameter 84 mm, in sea water", "Synthetic"),
            ("S-N curve", f"{c['curve_basis']}: N = {c['curve_intercept']:.1e} S^-{c['curve_m']:g}, S in MPa", "As held in mooring_fatigue.curves"),
            ("Design life", "20 years of 365.25 days; the history repeats for the whole life", "Synthetic; duration rule of the module"),
            ("Inspection divisor", "3 on the fatigue life", "Synthetic caller input; no code value is assumed"),
        ], "Table 3.2. Synthetic inputs, CALM buoy fatigue.")
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Hull", "150,000 t, LOA = LBP = 320 m, beam 58 m, draft 20 m", "assumed [B]"),
            ("Wind areas", "Frontal 1,000 m², lateral 5,000 m²", "assumed, supplied explicitly [B]"),
            ("Densities", "Air 1.225 kg/m³, water 1,025 kg/m³", "assumed [B]"),
            ("H7", "Wind 30 m/s at 45°, current 1 m/s at 90°", h7["case"] + " [B]"),
            ("H8", "Wind 0 m/s at 0°, current 1.5 m/s at 45°", h8["case"] + " [B]"),
        ], "Table 3.3. Synthetic environmental loads. Headings run from stern through starboard to bow [B]."),
        "<p>[M] Each line is the elastic multi-segment catenary with a frictionless grounded part: H constant along the line, V rising by w per unit length, T = √(H² + V²). Anchors are placed along each line's azimuth at the span that gives the stated pretension at zero offset. [S] The screen solves surge and sway equilibrium, load + Σ H_i e_i = 0 with e_i the unit vector from fairlead to anchor, by damped Newton with a polish, for the intact system and with each line removed in turn; stiffness is the central difference of the line force. The worst line to lose is the case with the smallest safety factor. Only the quasi-static offset is computed.</p>"
        f"<p>[C] <code>compute_fatigue_life</code> reads the Time (s) and kN columns, counts each line's cycles by rainflow (ASTM E1049-85, reapproved 2017, Sec. 5.4.4 assumed, half cycles at 0.5), divides each tension range by the nominal area ({c['nominal_area_clause']}: two bars, 2πd²/4, for chain) to get the stress range S in MPa, and sums Miner damage n/N with N = a_D S^-m. The history damage is scaled by design life over history duration (F103, n_i = v_i P_i T_D). Fatigue life is design life over damage; the inspection interval is the fatigue life over the caller's divisor. The unsourced legacy curves <code>CHAIN_SN_SEAWATER</code> and <code>WIRE_ROPE_SN_SEAWATER</code> are refused.</p>"
        "<p>[E] For each fluid, q = ρV²/2 in Pa. Multiply q by the corresponding area and signed "
        "coefficient for surge or sway. For yaw multiply q by lateral area, LOA and the moment coefficient. "
        "Add like components. Both current areas are LBP × draft = 320 × 20 = 6,400 m² [B, P]. "
        "The module uses LOA for LBP by default. Confirm the coefficient normalization for a real hull.</p>",
        f"<p>[H1] At touchdown V = 0 and T = H + w h on an inextensible line, so H0 = 1 000 000 − 1500 × 190 = 715 000 N. In the inextensible limit of [M], the span X of a grounded line is X = L − s + a asinh(s/a), with a = H/w and s = √(h² + 2 h a). Solving X(H0) gives X0 = {x0:.3f} m, so the anchor radius is 30 + X0.</p>"
        f"<p>[H2] Under F = 400 000 N along +x, with H(X) from H1, the offset d solves F = H(X0 + d) − H(X0 − d) + 2 H(√(X0² + d²)) d/√(X0² + d²); the last term is the two side lines. The root is d = {i['offset_x_m']:.3f} m, and L3, anchored on −x, carries the largest tension T ≈ H(X0 + d) + w h. For a breaking load of 8 000 000 N, MBL/T = {i['min_safety_factor']:.3f}. Evaluating the restoring force on the right at d ± 0.05 m and dividing its difference by 0.10 m gives K = {i['stiffness_along_load_N_per_m']:.2f} N/m.</p>"
        "<p>[H3] The norm of Σ H_i e_i + F is checked against 0.001 N using the unrounded anchors, offset and horizontal tensions. Each line has T − H ≈ w h and T = √(H² + (w (L − grounded length))²).</p>"
        f"<p>[H4] With L3 removed, L1 slackens once its span falls to L − h = 810 m (H = 0), and the side lines alone hold the load: F + H(X0 − d) = 2 H(√(X0² + d²)) d/√(X0² + d²), root d = {data['l3_removed_offset_x_m']:.3f} m. Each side line carries T ≈ H(√(X0² + d²)) + w h, giving MBL/T = {data['worst_case_min_safety_factor']:.3f}.</p>"
        f"<p>[H5] At zero offset every line of the one-sided spread carries H0 = 715 000 N along its azimuth (0°, 10°, 20°, 30°), so the resultant is H0 × |Σ e_i| = {data['f1_one_sided_zero_load_residual_N']:.3f} N; for the balanced spread the unit vectors cancel and the resultant is {data['balanced_zero_load_residual_N']:.3f} N.</p>"
        f"<p>[H6] A = 2π × 84² / 4 = 11 083.539 mm². L1: S = 200 000 / 11 083.539 = {l1['stress_range_MPa']:.3f} MPa and N = 6.0e10 × S^-3; the 21 points give 10 cycles of 200 kN (rainflow: ranges {c['rainflow_L1']['ranges_kN']}, counts {c['rainflow_L1']['counts']}), so D = 10 / N × (20 × 365.25 × 86 400 / 100) = {l1['damage']:.3f}, a fatigue life of 20 / D = {l1['fatigue_life_years']:.3f} years, and design life exceeded: {str(l1['design_life_exceeded']).lower()}. L2 (100 kN): D = {l2['damage']:.3f}, life {l2['fatigue_life_years']:.3f} years, inspection interval {l2['inspection_interval_years']:.3f} years, design life exceeded: {str(l2['design_life_exceeded']).lower()}.</p>"
        "<p>[H7] At 150,000 t the synthetic table [B] gives the mean of its 100,000 and 200,000 t rows. "
        "At 45° the wind coefficients (surge, sway, yaw) are (0.5, 0.25, 0.05). "
        "At 90° the current coefficients are (0, (0.55 + 0.60)/2, 0.05). "
        "Wind pressure is 1.225 × 30²/2 = 551.25 Pa and current pressure is 1,025 × 1²/2 = 512.5 Pa. "
        f"Sway is 551.25 × 5,000 × 0.25 + 512.5 × 6,400 × 0.575 = {h7['total_fy']:,.1f} N. "
        f"Yaw moment is (551.25 × 5,000 + 512.5 × 6,400) × 320 × 0.05 = {h7['total_mz']:,.0f} N·m.</p>"
        "<p>[H8] With the same hull and no wind, the 45° current coefficients are "
        "(0.5, (0.275 + 0.30)/2, 0.05) [B]. Pressure is 1,025 × 1.5²/2 = 1,153.125 Pa. "
        f"Surge is 1,153.125 × 6,400 × 0.5 = {h8['current_fx']:,.0f} N. "
        f"Sway is 1,153.125 × 6,400 × 0.2875 = {h8['current_fy']:,.0f} N.</p>",
        "<p>The report test [K] solves H1, H2 and H4 independently with the inextensible catenary and Brent's method. It checks the zero-load tensions at relative tolerance 1e-8, the anchor radius at 1e-7, the along-load offsets and the L3 tension at 1e-5, and the two H3 identities at 1e-6 and 1e-8 respectively. A regenerated report with a wrong offset or wrong CALM damage must fail the hand checks. Two clean builds must give identical bytes, and every manifest digest is read back. "
        "The revision K checks [K2] reuse that hand law: L1 to L4 must each occur once, each line's horizontal tension, the L3 tension and the minimum safety factors are checked at 1e-8 and the stiffness at 1e-7, and regenerated reports with missing or duplicate lines, wrong offsets, factors or stiffness must fail. They sit in a file the manifest does not bind, so the bound report test keeps the bytes of the reviewed revision. The module tests [T] add a Gauss-quadrature elastic check of mixed chain-polyester-chain spreads, refusals by input name and clearance to hull points.</p>"
        "<p>H6 is checked in the report test at relative tolerance 1e-9 from the formula alone, with the ratio of the L1 and L2 damage at 8 (m = 3). The F3 to F5 probes require a <code>ValueError</code> for each refused input. The CALM module tests [T] add rainflow counts, scatter-diagram weighting and the refusals of #8289.</p>"
        "<p>H7 and H8 use the public synthetic benchmark [B]. The builder checks H7 total sway and H8 "
        "current surge and sway within 1e-9 relative or 1e-6 N absolute [B]. Test [K3] independently "
        "computes all components and both lookups from the table formulas. No published physical load "
        "measurement is established for this assumed hull.</p>",
        "<p>The table rounds the solver results directly to three decimal places. The same results are stored separately in <a href=\"results.json\">results.json</a>: the spread-mooring solver results at 10 significant digits, the two force residuals to 0.001 N and the cross-load offset to 1e-6 m, because the digits beyond are platform round-off. The CALM results keep 13 significant digits, and the closed-form environmental loads are stored as computed.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        f"<p>F1 (fixed in revision B). Revision A did not check that the pretensioned pattern balances at zero offset or that the solved offset stays inside the anchor pattern. Four lines at azimuths 0°, 10°, 20° and 30° with the same load return an intact offset of {data['f1_one_sided_offset_m']:.3f} m, past the {data['f1_one_sided_anchor_radius_m']:.3f} m anchor radius, with a smallest safety factor of {data['f1_one_sided_min_safety_factor']:.3f}. The screen now returns <code>pattern_check</code> (zero-offset resultant {data['f1_one_sided_zero_load_residual_N']:.3f} N [H5], balanced: {str(data['f1_one_sided_balanced']).lower()}, tolerance 1e-6 of the summed horizontal pretension) and, per case, <code>lines_past_anchor</code> (intact: {', '.join(data['f1_one_sided_intact_lines_past_anchor'])}), with {data['f1_one_sided_warning_count']} warnings in <code>warnings</code>. The values are still returned, not refused. The balanced spread of section 3 has no warning. The test <code>test_spread_pattern_check_7849.py</code> fails on revision A with <code>KeyError: 'pattern_check'</code>.</p>"
        "<p>F3 to F5 (fixed by #8289, probed in revision D). Before that change <code>history_damage</code> returned 0.0 damage for a negative or NaN area and paired counts with ranges of another length; <code>MinersRuleDamage.compute</code> took NaN or negative cycles; <code>SNcurve.cycles_to_failure</code> took a NaN range. Each probe now raises <code>ValueError</code>, and the legacy unsourced chain curve is refused by <code>compute_fatigue_life</code>.</p>"
        "<p>F6 (#8316) and F8 (#8474). The build requires named refusals for negative wind speed, "
        "text current speed, missing draft, NaN heading and boolean displacement. F9 (#8474) gives "
        "the current its own lookup. In H7 the wind row would give CYc = 0.2875, half the required "
        "0.575 [B]. The report records the current lookup in <code>current_coefficients</code>.</p>"
        "<p>F7 (open). The default wind areas use an assumed 10 m freeboard [E] with no established "
        "source. Both cases require explicit wind areas. The library folds headings above 180°, and the folded "
        "port headings reverse sway and yaw (#6079, #5974). It can still clamp out-of-grid queries. The report refuses headings outside "
        "0° to 180° and displacements outside 100,000 to 200,000 t [B]. It stops on interpolation warnings. "
        "Port-side loads, other coefficient tables and OCIMF compliance are NOT_EVALUATED.</p>"
        "<p>F2 (open). <code>hydrodynamic_coefficients</code>, the FPSO mooring workflow, <code>component_database</code> and <code>visualization</code> are not reviewed; their results are not established by this report. <code>calm_buoy_fatigue</code> is reviewed from revision D for the single-history route; its scatter-diagram route is covered by the module tests only.</p>"
        "<p>Input checks probed and found to hold: a NaN heading and a boolean load are refused by name, a pretension below the hanging-line weight is refused, and a pretension above the line's reach is refused.</p>"
        "<p>NOT_EVALUATED: transient overshoot after a line breaks; yaw motion, wave-frequency and low-frequency motion; seabed friction; code safety-factor conformance (the screen reports MBL/T only); the fatigue safety factor and corrosion allowance of a design (caller inputs); physical validation.</p>",
        "<p>Confirm measured wind areas and the sign convention before applying loads to a vessel. Extend F2 to hydrodynamic coefficients next. The CALM scatter-diagram example remains open.</p>",
        f"<ul><li>[S] {kit.source_link(PACKAGE + '/' + SCREEN + '.py')}: spread-mooring screen.</li>"
        f"<li>[M] {kit.source_link(CATENARY)}: elastic multi-segment catenary. "
        '<a href="https://docs.nlr.gov/docs/fy08osti/41958.pdf#page=63">Jonkman, NREL/TP-500-41958 (2007), pp. 39–40</a>, '
        "Eqs. 2-37a/b describe a grounded line. The friction term vanishes in the zero-friction limit. "
        "Eq. 2-38 defines the grounded length. Irvine, <em>Cable Structures</em> (1981), §2.2 assumed "
        "(section unconfirmed).</li>"
        f"<li>[T] {kit.source_link('tests/marine_ops/marine_engineering/test_spread_mooring_screen.py')} and {kit.source_link('tests/marine_ops/marine_engineering/test_spread_independent.py')}: module tests.</li>"
        f"<li>[K] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        f"<li>[K2] {kit.source_link('tests/reporting/test_marine_engineering_report_checks_7923.py')}: revision K checks of every line, factor, stiffness, force balance and stored precision (not bound).</li>"
        f"<li>[F] {kit.source_link('tests/marine_ops/marine_engineering/test_spread_pattern_check_7849.py')}: F1 pattern-check test.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/' + CALM + '.py')}: CALM buoy mooring fatigue; DNV-OS-E301 (October 2008) Ch.2 Sec.2 F102 and F103 (module citations, clause locations assumed).</li>"
        f"<li>[C] {kit.source_link(CURVES)}: S-N curves; {c['curve_basis']} (module citation, table location assumed).</li>"
        f"<li>[T] {kit.source_link('tests/marine_ops/marine_engineering/test_calm_buoy_fatigue.py')} and {kit.source_link('tests/marine_ops/marine_engineering/test_calm_buoy_fatigue_inputs_7849.py')}: CALM module tests.</li>"
        f"<li>[K3] {kit.source_link(ENV_REPORT_TEST)}: revision L checks of H7, H8, the lookups, refusals and revision texts (not bound).</li>"
        f"<li>[E] {kit.source_link(f'{PACKAGE}/{OCIMF}.py')} implements the force and yaw equations.</li>"
        f"<li>[B] {kit.source_link(f'{BENCH}/cases.yaml')} and {kit.source_link(f'{BENCH}/{TABLE}')} "
        "provide the synthetic cases and coefficient laws. The benchmark cites OCIMF (2010), "
        "<em>Estimating the Environmental Loads on Anchoring Systems</em>, Fig. 1 and worksheet A2/B2 "
        "for headings. The orientation is assumed here.</li>"
        '<li>[P] Oh, Ham &amp; Ku, <a href="https://doi.org/10.3390/jmse8110898">J. Mar. Sci. Eng. '
        '8(11), 898 (2020)</a>, Eqs. (5)–(8), especially Eq. (7) for surge current, as cited by [B]. '
        'Application to this hull is assumed. No licensed coefficient data were used.</li>'
        "<li>[H1] to [H8]: hand calculations in section 5. [F1]: finding probe in section 8.</li></ul>"
        "<h3>Continual improvement</h3><p>Extend the independent checks to mixed lines and additional load headings.</p>",
    ]


STORED_DIGITS = 10


def stored(data):
    """Return the results.json form of ``calculate`` output.

    Iterative-solver floats keep 10 significant digits, so a rebuild is
    byte-identical across platforms (their 13th digit is round-off) and each
    stored value rounds to the same three decimals as the table. The two
    force residuals are kept to 0.001 N and the cross-load offset to 1e-6 m,
    the limits they are checked against; below those they are round-off. The
    inputs and the closed-form CALM and environmental results are kept as computed. Input domain:
    both residuals in [0, 0.001] N and a finite real cross-load offset (m);
    every other float must be finite (``kit.canonical`` refuses the rest).
    """
    from digitalmodel.common import validate

    residuals = {field: validate.in_range(field, data[field], 0, 0.001)
                 for field in ("force_polygon_residual_N", "balanced_zero_load_residual_N")}
    offset_y = validate.finite("offset_y_m", data["intact"]["offset_y_m"])

    def walk(value):
        if isinstance(value, dict):
            return {key: walk(item) for key, item in value.items()}
        if isinstance(value, list):
            return [walk(item) for item in value]
        if isinstance(value, float) and not isinstance(value, bool):
            return float(f"{value:.{STORED_DIGITS}g}")
        return value

    out = {key: (value if key in ("inputs", "calm_buoy_fatigue", "environmental_loading") else walk(value))
           for key, value in data.items()}
    for field, value in residuals.items():
        out[field] = round(value, 3) + 0.0
    out["intact"]["offset_y_m"] = round(offset_y, 6) + 0.0
    return kit.canonical(out)


def build(scratch, output_dir):
    """Write to a directory path using a scratch directory outside the checkout."""
    data = calculate(scratch)
    kit.build(SPEC, stored(data), sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
