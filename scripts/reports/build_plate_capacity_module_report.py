# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural/plate_capacity module report (#7844) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/structural/plate_capacity"
SPEC = kit.ReportSpec(
    slug="plate_capacity",
    title="Plate capacity module analysis",
    subtitle="Classical elastic plate buckling and Perry-Robertson first-yield strut strength",
    package=PACKAGE,
    reviewed_revision="4be4ae63887051f82e8fa2cde5f42c384d0e52aa",
    builder="scripts/reports/build_plate_capacity_module_report.py",
    report_test="tests/reporting/test_plate_capacity_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("__init__", "elastic_buckling", "classical_elastic_buckling", "perry_robertson")]
            + [f"tests/structural/plate_capacity/{name}.py" for name in
               ("test_elastic_buckling", "test_classical_elastic_buckling", "test_perry_robertson",
                "test_plate_capacity_bool_inputs")],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7844: API inventory of the closed-form core "
              "(elastic_buckling, classical_elastic_buckling, perry_robertson), a synthetic steel "
              "plate and strut worked by hand, open findings F1 (booleans accepted as numbers) and "
              "F2 (legacy calculators outside the report)."},
             {"revision": "B", "date": "2026-12-25", "change":
              "F1 fixed: the scalar checks of elastic_buckling, classical_elastic_buckling and "
              "perry_robertson refuse booleans, so plate_buckling_coefficient(True) raises ValueError "
              "instead of returning 4.0. The tests in test_plate_capacity_bool_inputs.py fail on "
              "revision A. No reported value changes."}],
    readme_intro=("inventories the closed-form core of\n"
                  "`src/digitalmodel/structural/plate_capacity` (square and rectangular elastic plate\n"
                  "buckling and the Perry-Robertson first-yield strut), works a synthetic steel plate\n"
                  "and strut against hand calculations, records finding F1 as fixed in revision B\n"
                  "and open finding F2. The\n"
                  "legacy calculators of the package are outside this revision. Clause conformance\n"
                  "is `NOT_EVALUATED`."),
)
INPUTS = {
    "material": {"E_MPa": 210000.0, "nu": 0.3, "fy_MPa": 355.0},
    "square_plate_mm": {"b": 800.0, "t": 12.0},
    "rectangular_plate_mm": {"a": 2000.0, "b": 800.0, "t": 12.0},
    "strut": {"L_over_r": 80.0, "eta": 0.2},
}


def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    import math

    from digitalmodel.structural.plate_capacity.classical_elastic_buckling import (
        governing_half_waves, plate_buckling_coefficient, rectangular_plate_elastic_buckling_stress,
    )
    from digitalmodel.structural.plate_capacity.elastic_buckling import (
        square_plate_elastic_buckling_stress,
    )
    from digitalmodel.structural.plate_capacity.perry_robertson import (
        perry_robertson_strength_ratio, perry_robertson_stress,
    )

    m, sq, rp, st = (INPUTS[k] for k in ("material", "square_plate_mm", "rectangular_plate_mm", "strut"))
    r = rp["a"] / rp["b"]
    lam = st["L_over_r"] / math.pi * math.sqrt(m["fy_MPa"] / m["E_MPa"])
    return kit.canonical({
        "inputs": INPUTS,
        "square_sigma_cr_MPa": square_plate_elastic_buckling_stress(
            youngs_modulus=m["E_MPa"], poisson_ratio=m["nu"], thickness=sq["t"], side_length=sq["b"]),
        "aspect_ratio": r,
        "governing_half_waves": governing_half_waves(r),
        "k_m2": plate_buckling_coefficient(r, half_waves=2),
        "k_m3": plate_buckling_coefficient(r, half_waves=3),
        "k_min": plate_buckling_coefficient(r),
        "rect_sigma_cr_MPa": rectangular_plate_elastic_buckling_stress(
            youngs_modulus=m["E_MPa"], poisson_ratio=m["nu"], thickness=rp["t"],
            length=rp["a"], width=rp["b"]),
        "transition_tie_half_waves": governing_half_waves(math.sqrt(6.0)),
        "strut_reduced_slenderness": lam,
        "strut_strength_ratio": perry_robertson_strength_ratio(
            reduced_slenderness=lam, imperfection_parameter=st["eta"]),
        "strut_stress_MPa": perry_robertson_stress(
            youngs_modulus=m["E_MPa"], yield_strength=m["fy_MPa"],
            slenderness_ratio=st["L_over_r"], imperfection_parameter=st["eta"]),
        "f1_boolean_aspect_refused": _refuses_bool(plate_buckling_coefficient),
    })


def _refuses_bool(function):
    """F1 check: True if a boolean aspect ratio raises ValueError."""
    try:
        function(True)
    except ValueError:
        return True
    return False


def sections(data):
    """The ten section bodies."""
    numbers = kit.number_rows([
        ("Square plate σ_cr (k = 4)", data["square_sigma_cr_MPa"], "MPa", "[E, H1]"),
        ("Aspect ratio a/b", data["aspect_ratio"], "dimensionless", "[H2]"),
        ("Governing half-waves m", data["governing_half_waves"], "—", "[C, H2]"),
        ("k at m = 2", data["k_m2"], "dimensionless", "[C, H2]"),
        ("k at m = 3 (minimum)", data["k_min"], "dimensionless", "[C, H2]"),
        ("Rectangular plate σ_cr", data["rect_sigma_cr_MPa"], "MPa", "[C, H2]"),
        ("Half-waves at the m = 2/3 tie, a/b = √6", data["transition_tie_half_waves"], "—", "[C, H2]"),
        ("Strut reduced slenderness λ̄", data["strut_reduced_slenderness"], "dimensionless", "[P, H3]"),
        ("Strut strength ratio σ/f_y", data["strut_strength_ratio"], "dimensionless", "[P, H3]"),
        ("Strut first-yield stress", data["strut_stress_MPa"], "MPa", "[P, H3]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("elastic_buckling", "E (any stress unit), ν, t and b (one length unit) → σ_cr in the unit of E"),
        ("classical_elastic_buckling", "a/b, optional m → k; E, ν, t, a, b → minimum σ_cr in the unit of E"),
        ("perry_robertson", "λ̄, η → σ/f_y; E, f_y, L/r, η → first-yield mean stress in the unit of f_y"),
    ])
    lam = data["strut_reduced_slenderness"]
    s = 1 + 0.2 + lam**2
    root = (s**2 - 4 * lam**2) ** 0.5
    return [
        f"<p>The closed-form core of <code>structural/plate_capacity</code> reproduces independent hand values for a synthetic steel plate and strut: square-plate elastic buckling stress {data['square_sigma_cr_MPa']:.3f} MPa with k = 4 [H1]; a 2000 × 800 mm plate governed by m = 3 half-waves with k = {data['k_min']:.6f} and σ_cr = {data['rect_sigma_cr_MPa']:.3f} MPa [H2]; and a pinned strut at L/r = 80 and η = 0.2 reaching first yield at {data['strut_stress_MPa']:.3f} MPa, {data['strut_strength_ratio']:.6f} of f_y [H3]. No defect changes a reported value. Finding F1 is fixed in revision B: booleans are refused, and <code>plate_buckling_coefficient(True)</code> raises ValueError (refused: {data['f1_boolean_aspect_refused']}). Open finding F2: the legacy calculators of the package are not covered. Clause conformance is NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package holds three closed-form modules with their own tests, the small-deflection bending coefficients in <code>elastic_bending</code> (which take a mesh-machine <code>PlateCase</code>) and a set of legacy calculators (<code>plateBucklingCal_*</code>, <code>PlateBuckling_212</code>, <code>StiffnerBuckling_Cal</code>, <code>calculations</code>, <code>DataProvision</code>). This revision covers the three closed-form modules below. The rest are follow-ups (F2).</p>{inventory}",
        "<p>All inputs are synthetic. Steel properties are typical values, not a grade specification.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Material", "E 210 000 MPa, ν 0.3, f_y 355 MPa", "Synthetic"),
            ("Square plate", "b 800 mm, t 12.000 mm", "Synthetic"),
            ("Rectangular plate", "a 2000 mm (load direction), b 800 mm, t 12.000 mm", "Synthetic"),
            ("Pinned strut", "L/r 80, η = e₀c/r² 0.2", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[E] Square plate simply supported on four edges under uniform uniaxial compression: σ_cr = k π² E/(12(1 − ν²)) (t/b)², k = 4. [C] Rectangular plate with r = a/b: k(r, m) = (m/r + r/m)² for m half-waves along the load and one across; the governing m is floor(r) or floor(r) + 1 (1 for r ≤ 1), the lower on a tie; σ_cr = σ_cr,square(b) × k/4. Adjacent modes exchange at r² = m(m + 1). [P] Perry-Robertson first yield of a bowed pinned strut: λ̄ = (L/r)/π × √(f_y/E); with s = 1 + η + λ̄², σ/f_y = 2/(s + √(s² − 4λ̄²)), the smaller root of λ̄²q² − s q + 1 = 0. All three are elastic, perfect-plate or first-yield models; none applies a resistance factor.</p>",
        f"<p>[H1] π² × 210 000/(12 × 0.91) = 189 800.085 MPa; (12/800)² = 2.25 × 10⁻⁴; σ_cr = 4 × 189 800.085 × 2.25 × 10⁻⁴ = {data['square_sigma_cr_MPa']:.3f} MPa.</p>"
        f"<p>[H2] r = 2000/800 = 2.5, between √6 = 2.449 and √12 = 3.464, so m = 3. k(2) = (0.8 + 1.25)² = 4.2025; k(3) = (1.2 + 0.833333)² = {data['k_m3']:.6f}. σ_cr = {data['square_sigma_cr_MPa']:.3f} × {data['k_m3']:.6f}/4 = {data['rect_sigma_cr_MPa']:.3f} MPa. At r = √6 both modes give k = 4.166667 and the lower, m = 2, is returned.</p>"
        f"<p>[H3] λ̄ = 80/π × √(355/210 000) = {lam:.6f}; λ̄² = {lam**2:.6f}; s = {s:.6f}; √(s² − 4λ̄²) = {root:.6f}; σ/f_y = 2/({s:.6f} + {root:.6f}) = {data['strut_strength_ratio']:.6f}; σ = 355 × {data['strut_strength_ratio']:.6f} = {data['strut_stress_MPa']:.3f} MPa. Check: the fibre stress σ[1 + η/(1 − σ/σ_E)] with σ_E = f_y/λ̄² returns f_y.</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H3 at relative tolerance 1e-12. A negative control regenerates a consistent report with a wrong strut stress and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] cover input refusal, mode transitions and limits.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (fixed in revision B). In revision A the input checks used <code>isfinite</code> and sign tests only, so <code>True</code> and <code>False</code> passed as 1 and 0: <code>plate_buckling_coefficient(True)</code> returned 4.0 and <code>perry_robertson_stress</code> accepted boolean modulus, yield strength and slenderness. Every scalar check of the three modules now refuses a boolean with ValueError, as <code>half_waves</code> already did; the tests [B] fail on revision A.</p>"
        "<p>F2 (open). The legacy calculators (<code>plateBucklingCal_G</code> to <code>_K</code>, <code>PlateBuckling_212</code>, <code>StiffnerBuckling_Cal</code>, <code>calculations</code>, <code>DataProvision</code>) and <code>elastic_bending</code> are not reviewed here. Their results are not established by this report.</p>"
        "<p>NOT_EVALUATED: thin-plate applicability, plasticity, imperfections and residual stress of the plate routes; DNV-RP-C201 or other code conformance; the bow and its calibration in the strut (the caller supplies η); physical validation.</p>",
        "<p>The next revision should extend the report to <code>elastic_bending</code> against its cited NASA TM-100928 and ADINA coefficients, and then to the legacy calculators one at a time (F2).</p>",
        f"<ul><li>[E] {kit.source_link(PACKAGE + '/elastic_buckling.py')}: square plate; MIT OpenCourseWare 2.080J (Fall 2013), Lecture 11, Eqs. 11.15–11.16 and Lecture 4, Eq. 4.60, as cited in the module.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/classical_elastic_buckling.py')}: rectangular plate; MIT 2.080J (Fall 2013), Lecture 11, Section 11.2, Eqs. 11.11–11.17, as cited in the module.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/perry_robertson.py')}: first-yield strut; <em>Aerospace Structures</em> (2022), section 11.4, Eqs. 11.77 and 11.83–11.85, as cited in the module (page not established).</li>"
        f"<li>[T] {kit.source_link('tests/structural/plate_capacity/test_elastic_buckling.py')}, {kit.source_link('tests/structural/plate_capacity/test_classical_elastic_buckling.py')}, {kit.source_link('tests/structural/plate_capacity/test_perry_robertson.py')}: module tests.</li>"
        f"<li>[B] {kit.source_link('tests/structural/plate_capacity/test_plate_capacity_bool_inputs.py')}: F1 boolean refusals.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H3]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
