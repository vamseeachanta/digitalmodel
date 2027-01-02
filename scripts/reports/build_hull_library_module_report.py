# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the hydrodynamics/hull_library module report (#3317) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run on synthetic inputs; no diffraction solver is run.
"""
import json
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/hydrodynamics/hull_library"
WAVE_SPECTRA = "src/digitalmodel/hydrodynamics/wave_spectra.py"
# The reviewed revision predates the citation correction in #9656.
REVIEWED_WAVE_SHA256 = "330a5dea6ca00ca6e3b1778d702fba484fc75c32e8a0ccc4363d51f428489bcc"
SPEC = kit.ReportSpec(
    slug="hull_library",
    title="Hull library module analysis",
    subtitle="Hull form lookup, panel mesh scaling, RAO database queries and RAO-based motion screening",
    package=PACKAGE,
    reviewed_revision="3c5c562bb424cc8023932c8d990c1c202c1e91a6",
    builder="scripts/reports/build_hull_library_module_report.py",
    report_test="tests/reporting/test_hull_library_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in ("__init__", "lookup", "mesh_scaler", "rao_database", "catalog")]
            + [f"{PACKAGE}/docs/agent-pack.md", f"{PACKAGE}/docs/worked-panel-scaling.md",
               WAVE_SPECTRA],
    changes=[{"revision": "A", "date": "2026-12-24", "change":
              "Initial module report for #3317: API inventory of the lookup, mesh-scaler, RAO-database "
              "and catalog motion modules; lookup scores, box-mesh scaling, inclusive RAO queries and "
              "spectral heave, pitch and point-acceleration values checked by hand; findings F1 to F3 "
              "filed as #6746, #6747 and #6748; no code changed."},
             {"revision": "B", "date": "2026-12-24", "change":
              "Reviewed revision moved to main 9f86486ee: F1 (#6746) fixed by #6847 (waterline_z added, "
              "draft datum and -1e-6 normal tolerance documented) and F3 (#6748) fixed by #6848 "
              "(refusal documented); waterline_z = 5 m case pinned; H1 refusal distance and score "
              "corrected to 3.448712 and 0.031787; F2 (#6747) remains open."},
             {"revision": "C", "date": "2026-12-26", "change":
              "Main f111c88ff uses signed draft (#7220) and resolves F2 (#6747) with stated screening "
              "coefficients (#6853). Recalculated displacement ratios and checked a dry mesh."}],
    readme_intro=("inventories the public lookup, mesh-scaling, RAO-database and\n"
                  "motion-screening API of `src/digitalmodel/hydrodynamics/hull_library`, checks\n"
                  "them against hand calculations on synthetic inputs and records the fixes for\n"
                  "F1 (#6847 and #7220), F2 (#6853) and F3 (#6848). Built-in displacements are\n"
                  "screening estimates. Diffraction, convergence and physical validation are\n"
                  "`NOT_EVALUATED`."),
)
INPUTS = {
    "lookup_target_m": {"loa": 260.0, "beam": 44.0, "draft": 13.0, "displacement_t": 100000.0},
    "lookup_refused_m": {"loa": 1000.0, "beam": 44.0, "draft": 13.0},
    "box_source_m": {"length": 100.0, "beam": 20.0, "draft": 5.0},
    "box_target_m": {"length": 150.0, "beam": 25.0, "draft": 7.0},
    "uniform_factor": 2.0,
    "keel_at_zero_waterline_z_m": 5.0,
    "dry_box_top_z_m": 10.0,
    "rao_query": {"stored_length_scale": [1.0, 1.5, 2.0], "range": [1.0, 1.5]},
    "sea_state": {"hs_m": 4.0, "tp_s": 10.0, "gamma": 3.3, "heading_deg": 0.0},
    "rao": {"freq_rad_s": [0.01, 10.0, 1000], "headings_deg": [0.0, 90.0, 180.0],
            "heave_m_per_m": 1.0, "pitch_rad_per_m": 0.01, "pitch_deg_per_m": 0.5729577951308232,
            "point_minus_cog_m": [30.0, 0.0, 0.0]},
}


def _box(length, beam, draft, z_top=0.0):
    """Open-top box below z_top with outward normals: bottom, two sides, two ends."""
    import numpy as np
    from digitalmodel.common import validate
    from digitalmodel.hydrodynamics.bemrosetta.models.mesh_models import PanelMesh

    length = validate.positive("length", length)
    beam = validate.positive("beam", beam)
    draft = validate.positive("draft", draft)
    z_top = validate.finite("z_top", z_top)
    xs, ys, zs = (0.0, length), (-beam / 2, beam / 2), (z_top - draft, z_top)
    vertices = np.array([[x, y, z] for x in xs for y in ys for z in zs], float)

    # Vertex index = 4 * x_index + 2 * y_index + z_index.
    panels = np.array([
        [0, 2, 6, 4], [0, 4, 5, 1], [2, 3, 7, 6], [0, 1, 3, 2], [4, 6, 7, 5],
    ])
    with np.errstate(over="ignore", invalid="ignore"):
        mesh = PanelMesh(vertices=vertices, panels=panels, name="box")
    if not np.isfinite(mesh.panel_areas).all() or mesh.panel_areas.min() <= 0:
        raise ValueError("Box dimensions must give finite positive panel areas")
    return mesh


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    if scratch == "":
        raise ValueError("Specify a non-empty scratch directory")
    kit.check_scratch(scratch)
    import numpy as np
    from digitalmodel.common import validate
    from digitalmodel.hydrodynamics.hull_library import (
        HullCatalog, HullLookup, HullLookupTarget, HullProfile, HullStation, HullType,
        RAODatabase, RAODatabaseEntry, ScaleDimensions, SeaStateDefinition, get_hull_form,
        scale_mesh_to_target, scale_mesh_uniform, validate_scaled_mesh,
    )
    from digitalmodel.hydrodynamics.hull_library.lookup import _BUILTIN_HULLS
    from digitalmodel.hydrodynamics.models import RAOData

    t = INPUTS["lookup_target_m"]
    matches = HullLookup().find_closest(
        HullLookupTarget(t["loa"], t["beam"], t["draft"], displacement_t=t["displacement_t"]), n=3)
    r = INPUTS["lookup_refused_m"]
    try:
        get_hull_form({"loa_m": r["loa"], "beam_m": r["beam"], "draft_m": r["draft"]})
        refused = "returned"
    except ValueError as exc:
        refused = str(exc)

    s, g = INPUTS["box_source_m"], INPUTS["box_target_m"]
    box = _box(s["length"], s["beam"], s["draft"])
    scaled = scale_mesh_to_target(box, ScaleDimensions(s["length"], s["beam"], s["draft"]),
                                  ScaleDimensions(g["length"], g["beam"], g["draft"]))
    uniform = scale_mesh_uniform(box, INPUTS["uniform_factor"])
    dims = ScaleDimensions(s["length"], s["beam"], s["draft"])
    raised = _box(s["length"], s["beam"], s["draft"], z_top=s["draft"])
    keel_at_zero = validate_scaled_mesh(raised, dims)
    keel_at_zero_wl = validate_scaled_mesh(raised, dims, waterline_z=INPUTS["keel_at_zero_waterline_z_m"])
    dry = validate_scaled_mesh(_box(s["length"], s["beam"], s["draft"], z_top=INPUTS["dry_box_top_z_m"]), dims)

    q = INPUTS["rao_query"]
    rr = INPUTS["rao"]
    freqs = np.linspace(*rr["freq_rad_s"][:2], int(rr["freq_rad_s"][2]))
    heads = np.array(rr["headings_deg"])

    def rao(heave=0.0, pitch=0.0):
        amp = np.zeros((freqs.size, heads.size, 6))
        amp[:, :, 2] = validate.non_negative("heave", heave)
        amp[:, :, 4] = validate.non_negative("pitch", pitch)
        return RAOData(frequencies=freqs, directions=heads, amplitudes=amp, phases=np.zeros_like(amp))

    db = RAODatabase()
    for i, value in enumerate(q["stored_length_scale"]):
        db.store(RAODatabaseEntry(variation_id=f"v{i}", hull_params={"length_scale": value}, rao_data=rao()))
    hits = sorted(e.variation_id for e in db.query({"length_scale": tuple(q["range"])}))

    stations = [HullStation(x_position=x, waterline_offsets=[(0.0, 10.0), (10.0, 10.0)]) for x in (0.0, 100.0)]
    catalog = HullCatalog()
    catalog.register_hull(HullProfile(name="box", hull_type=HullType.BARGE, stations=stations, length_bp=100.0,
                                      beam=20.0, draft=5.0, depth=10.0, source="synthetic"))
    ss_in = INPUTS["sea_state"]
    ss = SeaStateDefinition(significant_height=ss_in["hs_m"], peak_period=ss_in["tp_s"],
                            gamma=ss_in["gamma"], heading=ss_in["heading_deg"])
    lever = tuple(rr["point_minus_cog_m"])
    cog = (0.0, 0.0, 0.0)
    degrees = rao(pitch=rr["pitch_deg_per_m"])
    degrees.rotation_unit = "deg/m"
    try:
        with np.errstate(over="raise", invalid="raise"):
            motions = catalog.compute_motions("box", ss, rao(rr["heave_m_per_m"], rr["pitch_rad_per_m"]))
            acc_heave = catalog.compute_accelerations("box", ss, rao(heave=rr["heave_m_per_m"]), lever, cog)
            acc_pitch = catalog.compute_accelerations("box", ss, rao(pitch=rr["pitch_rad_per_m"]), lever, cog)
            acc_pitch_deg = catalog.compute_accelerations("box", ss, degrees, lever, cog)
    except FloatingPointError as exc:
        raise ValueError("Invalid heave or pitch response power") from exc
    return kit.canonical({
        "inputs": INPUTS,
        "lookup": [{"hull_id": m.hull_id, "score": m.similarity_score, "factors": m.scaling_factors,
                    "displacement_ratio": m.displacement_ratio, "source": m.source} for m in matches],
        "lookup_refused": refused,
        "builtin_cb": {h["hull_id"]: None if h["displacement_t"] is None else
                       h["displacement_t"] / (1.025 * h["loa_m"] * h["beam_m"] * h["draft_m"])
                       for h in _BUILTIN_HULLS},
        "scale_factors": list(scaled.scale_factors),
        "box_areas_m2": {"source": [float(a) for a in box.panel_areas],
                         "scaled": [float(a) for a in scaled.mesh.panel_areas],
                         "uniform": float(uniform.total_area)},
        "validation": scaled.validation,
        "keel_at_zero": {"draft_m": keel_at_zero["actual_dims"]["draft_m"],
                         "bounding_box_ok": keel_at_zero["bounding_box_ok"]},
        "keel_at_zero_waterline_5": {"draft_m": keel_at_zero_wl["actual_dims"]["draft_m"],
                                     "bounding_box_ok": keel_at_zero_wl["bounding_box_ok"]},
        "keel_above_waterline": {"draft_m": dry["actual_dims"]["draft_m"],
                                 "bounding_box_ok": dry["bounding_box_ok"]},
        "rao_query_hits": hits,
        "motions": motions.significant_values,
        "acc_vertical_m_s2": {"heave": acc_heave["vertical"], "pitch_rad": acc_pitch["vertical"],
                              "pitch_deg": acc_pitch_deg["vertical"]},
    })


def sections(data):
    """Render the complete result mapping from calculate, with finite real table values."""
    from digitalmodel.common import validate

    lk, v, mo, acc = data["lookup"], data["validation"], data["motions"], data["acc_vertical_m_s2"]
    areas, cb = data["box_areas_m2"], data["builtin_cb"]
    refusal = data["lookup_refused"]
    if refusal != "no similar hull: the nearest is 'FPSO-320' with score 0.032 (minimum 0.05)":
        raise ValueError("Expected the FPSO-320 minimum-score refusal")
    for name, values, size in (
        ("lookup score", [match["score"] for match in lk], 3),
        ("scale_factors", data["scale_factors"], 3),
        ("scaled panel areas", areas["scaled"], 5),
    ):
        if validate.finite_values(name, values).shape != (size,):
            raise ValueError(f"{name} must contain {size} values")
    for row, fields in (
        (lk[0], ("displacement_ratio",)),
        (areas, ("uniform",)),
        (v, ("max_aspect_ratio", "high_aspect_panels")),
        (mo, ("heave_sig", "pitch_sig")),
        (acc, ("heave", "pitch_rad", "pitch_deg")),
        (cb, ("BOX-50", "FST-100", "FST-150", "LNGC-250")),
    ):
        for field in fields:
            validate.finite(field, row[field])
    for case in ("keel_at_zero", "keel_at_zero_waterline_5", "keel_above_waterline"):
        validate.finite(f"{case} draft_m", data[case]["draft_m"])
    numbers = kit.number_rows([
        *[(f"Similarity score, {m['hull_id']}", f"{m['score']:.6f}", "dimensionless", "[L, H1]") for m in lk],
        ("Displacement ratio, FPSO-260", f"{lk[0]['displacement_ratio']:.6f}", "dimensionless", "[L, H1]"),
        ("Best score, 1000 m target (FPSO-320)", refusal, "dimensionless", "[L, H1]"),
        ("Scale factors sx, sy, sz", ", ".join(f"{f:g}" for f in data["scale_factors"]), "dimensionless", "[M, H2]"),
        ("Scaled bottom, side, end panel area", ", ".join(f"{areas['scaled'][i]:g}" for i in (0, 1, 3)),
         "m²", "[M, H2]"),
        ("Uniform ×2 total area", f"{areas['uniform']:g}", "m²", "[M, H2]"),
        ("Maximum panel aspect ratio after scaling", f"{v['max_aspect_ratio']:.6f}", "dimensionless", "[M, H2]"),
        ("Panels with aspect ratio above 10", v["high_aspect_panels"], "count", "[M, H2]"),
        ("Draft read with keel at z = 0, default waterline_z = 0", f"{data['keel_at_zero']['draft_m']:g}", "m", "[M, F1]"),
        ("Draft read with keel at z = 0, waterline_z = 5 m", f"{data['keel_at_zero_waterline_5']['draft_m']:g}", "m", "[M, F1]"),
        ("Dry box, keel at z = 5 m, waterline_z = 0", f"{data['keel_above_waterline']['draft_m']:g}", "m", "[M, F1]"),
        ("RAO query hits, length_scale in [1.0, 1.5]", ", ".join(data["rao_query_hits"]), "—", "[R, H3]"),
        ("Heave significant amplitude", f"{mo['heave_sig']:.6f}", "m", "[C, H4]"),
        ("Pitch significant amplitude", f"{mo['pitch_sig']:.6f}", "rad", "[C, H4]"),
        ("Vertical acceleration, heave RAO 1 m/m", f"{acc['heave']:.6f}", "m/s²", "[C]"),
        ("Vertical acceleration, pitch 0.01 rad/m at 30 m", f"{acc['pitch_rad']:.6f}", "m/s²", "[C, H5]"),
        ("Same pitch given as 0.573 deg/m", f"{acc['pitch_deg']:.6f}", "m/s²", "[C, H5]"),
        ("Built-in Cb, BOX-50 / FST-100 / FST-150 / LNGC-250",
         f"{cb['BOX-50']:.3f} / {cb['FST-100']:.3f} / {cb['FST-150']:.3f} / {cb['LNGC-250']:.3f}",
         "dimensionless", "[L, F2]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("lookup", "target length, beam, draft m and displacement t → nearest hull, score 0-1, scale factors, displacement ratio"),
        ("mesh_scaler", "panel mesh in m and scale factors or source/target dimensions m → scaled mesh, validation dict"),
        ("rao_database", "variation id, hull parameters, RAOData → in-memory store, inclusive range query, Parquet file"),
        ("catalog", "hull profile, sea state Hs m, Tp s, heading deg, RAOData → significant motions, point accelerations m/s²"),
    ])
    return [
        f"<p>The nearest-hull lookup, panel mesh scaler, RAO database query and RAO-based motion screen of <code>hydrodynamics/hull_library</code> reproduce independent hand values on synthetic inputs: lookup scores {lk[0]['score']:.6f}, {lk[1]['score']:.6f} and {lk[2]['score']:.6f} [H1], exact face areas of a scaled box [H2], inclusive range queries [H3], heave significant amplitude {mo['heave_sig']:.6f} m = Hs/2 for a unit heave RAO [H4] and the pitch lever-arm acceleration ratio 0.3 in rad/m and deg/m [H5]. All three findings are fixed on main. F1 specifies signed draft (#6847 and #7220), F2 uses stated block coefficients (#6853) and F3 documents the lookup refusal (#6848). The built-in displacement ratios are screening estimates. Screening result. Verify with a qualified engineer before use. Diffraction results, mesh convergence and physical validation are NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package holds hull profiles, panel mesh generators, scalers and refiners, a nearest-hull lookup, RAO stores and a catalog that turns RAOs into spectral motions. This report checks four modules on the decision path hull form → mesh → RAO → motion. Mesh generation, decimation, B-rep surfaces, column-pontoon forms and RAO extraction are covered by the knowledge pack [A], the panel-scaling example [W] and the module tests, not here.</p><p>The table lists positional method parameters. The functions <code>closest_hull</code> and <code>validate_scaled_mesh</code> take <code>catalog</code> and <code>waterline_z</code> by keyword only, respectively. Both <code>compute_motions</code> and <code>compute_accelerations</code> also take keyword-only limits <code>max_uncovered_m0_fraction</code> (default 0.05) and <code>heading_tolerance_deg</code> (default 22.5°). The supplied grid spans the response band and the heading matches exactly.</p>{inventory}",
        "<p>All inputs are synthetic; no vessel data are used.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Lookup target", "L 260 m, B 44 m, T 13 m, Δ 100 000 t", "Synthetic, near FPSO-260"),
            ("Lookup refusal target", "L 1000 m, B 44 m, T 13 m", "Synthetic, out of range"),
            ("Box mesh", "100 × 20 × 5 m, five quad panels without a lid, top z = 0, 5 or 10 m", "Synthetic"),
            ("Scaling target", "150 × 25 × 7 m; uniform factor 2", "Synthetic"),
            ("RAO query", "length_scale 1.0, 1.5, 2.0 stored; range [1.0, 1.5]", "Synthetic"),
            ("Sea state", "JONSWAP Hs 4 m, Tp 10 s, γ 3.3, heading 0°", "Synthetic"),
            ("RAOs", "1000 frequencies 0.01-10 rad/s; headings 0°, 90°, 180°; heave 1 m/m; pitch 0.01 rad/m (0.573 deg/m); zero phase", "Synthetic"),
            ("Point relative to COG", "(30, 0, 0) m", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[L] distance d = √((ΔL/200)² + (ΔB/40)² + (ΔT/12)²) with the package's reference lengths 200, 40 and 12 m; score = e^−d; a best score below <code>MIN_SIMILARITY_SCORE</code> = 0.05 is refused. The reference lengths and the 0.05 threshold are local screening conventions stated in the source, not physical tolerances. Scale factors are target/candidate per axis; displacement ratio is target/candidate and does not enter the score. [M] Parametric scaling multiplies x, y and z by sx, sy, sz and recomputes normals and areas; validation requires relative error strictly below 1 % in each target dimension, panel areas above 1e-4 m² and normals with dot(n, centre − centroid) &gt; −1e-6, and counts panels with edge ratio above 10. [R] Query bounds are inclusive; reversed or NaN bounds raise. [C] The JONSWAP spectrum is sampled on the response grid 0.02-8 rad/s, 400 points, and rescaled so 4√m0 = Hs; the response spectrum is |RAO|² S(ω), the RAO is linear-interpolated with zero outside its range and the significant amplitude is 2√m0. The vertical acceleration magnitude is ω² |heave − pitch·dx + roll·dy|, with deg/m rotations converted to rad/m. The common phase reversal from the second derivative drops out of the magnitude.</p>",
        "<p>[H1] Target (260, 44, 13) m. FPSO-260 (260, 46, 14): d = √(0 + 0.05² + (1/12)²) = 0.097183, score = 0.907390. LNGC-250 (250, 43, 11.5): d = √(0.05² + 0.025² + 0.125²) = 0.136931, score = 0.872031. LNGC-300 (300, 50, 13): d = √(0.2² + 0.15²) = 0.25, score = 0.778801. FPSO-260 factors 1, 44/46 = 0.956522, 13/14 = 0.928571; with assumed Cb = 0.85 and density 1.025 t/m³, Δ = 0.85 × 1.025 × 260 × 46 × 14 = 145 882.1 t. The displacement ratio is 100 000/145 882.1 = 0.685485. Target (1000, 44, 13) against FPSO-320 (320, 60, 18): d = √(11.56 + 0.16 + 0.173611) = √11.893611 = 3.448712, score = 0.031787 &lt; 0.05, refused.</p>"
        "<p>[H2] Factors 150/100 = 1.5, 25/20 = 1.25, 7/5 = 1.4. Areas: bottom 100 × 20 = 2000 → 150 × 25 = 3750 m²; side 100 × 5 = 500 → 150 × 7 = 1050 m²; end 20 × 5 = 100 → 25 × 7 = 175 m²; total 3200 → 6200 m². Uniform ×2 multiplies the area by 4: 12 800 m². Edge ratios: bottom 150/25 = 6, sides 150/7 = 21.428571, ends 25/7 = 3.571429; two panels exceed 10.</p>"
        "<p>[H3] Of 1.0, 1.5 and 2.0, the inclusive range [1.0, 1.5] holds 1.0 and 1.5: v0 and v1.</p>"
        "<p>[H4] With 4√m0 = Hs on the grid and a unit heave RAO across the whole grid, heave = 2√m0 = Hs/2 = 2 m. A constant pitch RAO of 0.01 rad/m gives 0.01 × 2 = 0.02 rad.</p>"
        "<p>[H5] The vertical displacement terms are −pitch · dx and heave. Both acceleration magnitudes carry ω², so the ratio of significant values is |0.01 × 30| = 0.3 for this nonzero spectrum. On the stated grid, trapezoidal integration with σ = 0.07 below the peak and 0.09 above gives 2√m4 = 2.241431 m/s² for unit heave and 0.3 × 2.241431 = 0.672429 m/s² for pitch. The fourth moment depends on the upper cutoff. 0.5729578 deg/m × π/180 = 0.01 rad/m, so the deg/m input must give the same value.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H5: relative 1e-12 for closed forms and 1e-9 for spectral ratios. A negative control regenerates a consistent report with a wrong lookup score and requires the hand checks to fail. Two clean builds must give identical bytes. "
        "The test checks the current files against the manifest and the reviewed revision against its recorded hashes. "
        "Of the package sources in <code>reviewed_sources</code>, only <code>wave_spectra.py</code> differs from that revision. "
        "The report test [Q] has also changed since that revision. It now compares the syntax trees of both versions of "
        "<code>wave_spectra.py</code> after removing docstrings to check that the citation correction leaves the calculation unchanged. "
        "The F1 datum cases are pinned: with the keel at z = 0 the default <code>waterline_z = 0</code> reads draft 0 m and fails the bounding-box check, and <code>waterline_z = 5</code> m reads draft 5 m and passes it. Raising the keel to 5 m above the waterline gives −5 m and fails. The F2 checks cover every built-in coefficient and all three displacement ratios.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed on main, <a href=\"https://github.com/vamseeachanta/digitalmodel/issues/6746\">#6746</a>, by <a href=\"https://github.com/vamseeachanta/digitalmodel/pull/6847\">#6847</a>). Before 42cf7bec3, <code>validate_scaled_mesh</code> read draft as |z_min|, which assumed the waterline at z = 0 without saying so, and its docstring stated a positive normal dot product while the code accepted values above −1e-6. The signed draft in <a href=\"https://github.com/vamseeachanta/digitalmodel/pull/7220\">#7220</a> is <code>waterline_z − z_min</code>. For the dry mesh, 0 − 5 = −5 m fails the bounding-box check. Absolute depth would incorrectly pass. The 100 × 20 × 5 m box with its keel at z = 0 reads draft 0 m and fails the bounding-box check with the default, and reads draft 5 m and passes with <code>waterline_z = 5</code>.</p>"
        f"<p>F2 (fixed on main, <a href=\"https://github.com/vamseeachanta/digitalmodel/issues/6747\">#6747</a>, by <a href=\"https://github.com/vamseeachanta/digitalmodel/pull/6853\">#6853</a>). With L taken as overall length, Cb = Δ/(1.025 L B T) gives {cb['BOX-50']:.3f} for the rectangular box by geometry. The FST and FPSO value {cb['FST-100']:.3f} and LNGC value {cb['LNGC-250']:.3f} are screening assumptions. Vessel-specific displacements are not established because no measured data are supplied. SEMI-100 has no displacement or coefficient in the lookup. Its bounding box includes open water. Displacement does not affect the score.</p>"
        "<p>F3 (fixed on main, <a href=\"https://github.com/vamseeachanta/digitalmodel/issues/6748\">#6748</a>, by <a href=\"https://github.com/vamseeachanta/digitalmodel/pull/6848\">#6848</a>). <code>HullLookup.get_hull_form</code> and the module-level <code>get_hull_form</code> raise <code>ValueError</code> when the best score is below 0.05, as H1 shows. Before 9f86486ee their docstrings listed only missing or invalid dimensions; at the reviewed revision both name the <code>MIN_SIMILARITY_SCORE</code> refusal.</p>"
        "<p>Observation (no fault). Catalog candidates are scored on length between perpendiculars and panel-catalog candidates on length overall, as <code>closest_hull</code> documents; a target length should use the supplied catalog's convention.</p>"
        "<p>NOT_EVALUATED: diffraction RAOs for any hull, mesh convergence, generated hull surface fidelity, panel normals on curved hulls, built-in hull provenance, motion criteria and physical validation. The 2√m0 significant amplitude is the package's narrow-band convention; its accuracy for broad spectra is not established here.</p>",
        "<p>Use measured displacement before relying on a ratio for a particular vessel. A diffraction run of the scaled box against an analytic or published box-barge RAO would be the next validation case for the scale → RAO → motion chain.</p>",
        f"<ul><li>[L] {kit.source_link(PACKAGE + '/lookup.py')}: nearest-hull lookup, built-in hulls, score threshold.</li>"
        f"<li>[M] {kit.source_link(PACKAGE + '/mesh_scaler.py')}: uniform, parametric and target scaling and validation.</li>"
        f"<li>[R] {kit.source_link(PACKAGE + '/rao_database.py')}: RAO store and inclusive range query.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/catalog.py')}: spectral motions and point accelerations; response grid from {kit.source_link(WAVE_SPECTRA)} (RESPONSE_FREQ_MAX 8 rad/s, RESPONSE_N_POINTS 400).</li>"
        f"<li>[A] {kit.source_link(PACKAGE + '/docs/agent-pack.md')}: module knowledge pack.</li>"
        f"<li>[W] {kit.source_link(PACKAGE + '/docs/worked-panel-scaling.md')}: worked panel-scaling example.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H5]: hand calculations in section 5. Independent checks use <a href=\"https://github.com/shiplab/vesseljs/blob/dev/source/jsm/ship/Hull.js\">Vessel.js Hull</a> for the volume ratio Cb = ∇/(L B T), <a href=\"https://github.com/MHKiT-Software/MHKiT-Python/blob/main/mhkit/wave/resource.py\">MHKiT wave resource</a> for the JONSWAP shape and Hm0 = 4√m0, and <a href=\"https://github.com/cybergalactic/MSS/blob/master/LIBRARY/kinematics/Hmtrx.m\">MSS Hmtrx</a> for the lever arm. Grid rescaling and the use of half the significant height for response amplitude follow the package. No standard clause is cited.</li></ul>",
    ]


def build(scratch, output_dir):
    """Build from an external scratch directory into a nonempty output path.

    Both arguments accept path strings or Path objects. The output directory
    must differ from the checkout root.
    """
    if output_dir == "" or Path(output_dir).resolve() == kit.ROOT:
        raise ValueError("Specify an output directory distinct from the checkout root")
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)
    path = Path(output_dir) / "manifest.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    reviewed = {name: manifest["sources"][name] for name in SPEC.sources}
    reviewed[WAVE_SPECTRA] = REVIEWED_WAVE_SHA256
    manifest["reviewed_sources"] = reviewed
    path.write_text(kit.json_text(manifest), encoding="utf-8", newline="\n")


if __name__ == "__main__":
    # Path("") becomes the current directory before the kit calls build.
    if any(arg in ("", "--scratch=", "--output-dir=") for arg in sys.argv[1:]):
        raise SystemExit("Specify non-empty scratch and output directories")
    kit.main(build, __doc__)
