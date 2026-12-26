# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Build the structural/plate_capacity module report (#7844) from committed code.

Both --scratch (outside the checkout) and --output-dir must be explicit.
Only public package functions run; no licensed solver is used.
"""
import dataclasses
from fractions import Fraction
import math
from pathlib import Path
import sys

sys.path.insert(0, str(Path(__file__).resolve().parent))
import module_report_kit as kit  # noqa: E402

PACKAGE = "src/digitalmodel/structural/plate_capacity"
SPEC = kit.ReportSpec(
    slug="plate_capacity",
    title="Plate capacity module analysis",
    subtitle="Classical elastic plate buckling, Perry-Robertson first-yield strut strength and square-plate bending",
    package=PACKAGE,
    reviewed_revision="fe0c5a6540cae08783255ebb94c67603454fdd14",
    builder="scripts/reports/build_plate_capacity_module_report.py",
    report_test="tests/reporting/test_plate_capacity_module_report.py",
    sources=[f"{PACKAGE}/{name}.py" for name in
             ("__init__", "elastic_buckling", "classical_elastic_buckling", "perry_robertson",
              "elastic_bending")]
            + [f"tests/structural/plate_capacity/{name}.py" for name in
               ("test_elastic_buckling", "test_classical_elastic_buckling", "test_perry_robertson",
                "test_plate_capacity_bool_inputs")]
            + ["tests/structural/mesh_machine/test_supported_square.py"],
    changes=[{"revision": "A", "date": "2026-12-25", "change":
              "Initial module report for #7844: API inventory of the closed-form core "
              "(elastic_buckling, classical_elastic_buckling, perry_robertson), a synthetic steel "
              "plate and strut worked by hand, open findings F1 (booleans accepted as numbers) and "
              "F2 (legacy calculators outside the report)."},
             {"revision": "B", "date": "2026-12-25", "change":
              "F1 fixed: the scalar checks of elastic_buckling, classical_elastic_buckling and "
              "perry_robertson refuse Python booleans, so plate_buckling_coefficient(True) raises ValueError "
              "instead of returning 4.0. The tests in test_plate_capacity_bool_inputs.py fail on "
              "revision A. No reported value changes."},
             {"revision": "C", "date": "2026-12-25", "change":
              "elastic_bending added: a synthetic 800 mm square plate under 0.02 MPa, simply "
              "supported and clamped, worked by hand (H4, H5), and the rounded simply supported "
              "coefficients compared with an independent Navier double series (N). No defect "
              "needing a code change was found. The reviewed revision moves to main b9db0af4, "
              "which holds the revision B fix. No earlier reported value changes."},
             {"revision": "D", "date": "2026-12-25", "change":
              "The clamped coefficients are checked against an independent Ritz-Galerkin "
              "solution (G, 12 x 12 even polynomial terms, exact rational arithmetic). The edge coefficient -0.0513 lies "
              "within half a unit of its last digit. Open finding F3: the centre moment "
              "coefficient 0.0231 is 0.85 % above the Galerkin 0.022905 and alpha 0.00126 is "
              "0.42 % below 0.0012653. No code or reported value changes."},
             {"revision": "D.1", "date": "2026-12-26", "change":
              "Extend the F1 scalar checks to NumPy booleans in all three closed-form modules. "
              "The reported engineering values are unchanged."}],
    readme_intro=("inventories the closed-form core of\n"
                  "`src/digitalmodel/structural/plate_capacity` (square and rectangular elastic plate\n"
                  "buckling and the Perry-Robertson first-yield strut), works a synthetic steel plate\n"
                  "and strut against hand calculations, records the F1 fixes in revisions B and D.1\n"
                  "and open finding F2. Revision C adds the small-deflection square-plate bending\n"
                  "coefficients of `elastic_bending` (H4, H5) and checks the simply supported ones\n"
                  "against a Navier double series. Revision D checks the clamped\n"
                  "ones against a Ritz-Galerkin solution and records open finding F3. The\n"
                  "legacy calculators of the package are outside this revision. Clause conformance\n"
                  "is `NOT_EVALUATED`."),
)
INPUTS = {
    "material": {"E_MPa": 210000.0, "nu": 0.3, "fy_MPa": 355.0},
    "square_plate_mm": {"b": 800.0, "t": 12.0},
    "rectangular_plate_mm": {"a": 2000.0, "b": 800.0, "t": 12.0},
    "strut": {"L_over_r": 80.0, "eta": 0.2},
    "bending_square_plate": {"a_mm": 800.0, "t_mm": 12.0, "q_MPa": 0.02},
}
NAVIER_TERMS = 801  # odd m and n below this bound


def navier_square(terms=NAVIER_TERMS, nu=0.3):
    """Comparator N: centre w and M coefficients of a simply supported square.

    Navier double series over odd m, n with a = b; independent of the package.
    """
    w = m = 0.0
    for i in range(1, terms, 2):
        for j in range(1, terms, 2):
            sign = (-1) ** ((i + j) // 2 - 1)
            w += sign / (i * j * (i * i + j * j) ** 2)
            m += sign * (i * i + nu * j * j) / (i * j * (i * i + j * j) ** 2)
    return 16 * w / math.pi**6, 16 * m / math.pi**4


GALERKIN_TERMS = 12  # even Legendre terms per direction


def galerkin_clamped_square(terms=GALERKIN_TERMS, nu=Fraction(3, 10)):
    """Comparator G: centre w, centre M and edge-midpoint M coefficients, clamped square.

    Ritz-Galerkin on [-1, 1]^2 (a = 2) with the clamped, doubly symmetric basis
    (1 - x^2)^2 x^2i (1 - y^2)^2 y^2j and D = q = 1. On a clamped boundary the
    Gaussian-curvature energy term integrates to zero, so the stiffness is the
    integral of the Laplacian products. Integrals and the solve are exact
    rational arithmetic, so the result does not depend on the platform; the
    x-y symmetry c_ij = c_ji reduces the unknowns. Independent of the package.
    """
    def integral(a, b):
        return sum(Fraction(2 * ca * cb, pa + pb + 1)
                   for pa, ca in a.items() for pb, cb in b.items() if (pa + pb) % 2 == 0)

    def value(poly, t):
        return sum(c * Fraction(t) ** p for p, c in poly.items())

    basis = [{2 * i: 1, 2 * i + 2: -2, 2 * i + 4: 1} for i in range(terms)]
    second = [{p - 2: c * p * (p - 1) for p, c in g.items() if p >= 2} for g in basis]
    p0 = [[integral(a, b) for b in basis] for a in basis]
    p2 = [[integral(a, b) for b in basis] for a in second]
    p22 = [[integral(a, b) for b in second] for a in second]
    load = [integral(g, {0: 1}) for g in basis]

    def k(i, j, m, n):
        return p22[i][m] * p0[j][n] + p2[i][m] * p2[n][j] + p2[m][i] * p2[j][n] + p0[i][m] * p22[j][n]

    pairs = [(i, j) for i in range(terms) for j in range(i, terms)]

    def columns(m, n):
        return [(m, n)] if m == n else [(m, n), (n, m)]

    rows = []
    for i, j in pairs:
        row = [sum(k(i, j, a, b) for a, b in columns(m, n)) for m, n in pairs]
        rows.append(row + [load[i] * load[j]])
    size = len(pairs)
    for c in range(size):
        pivot = rows[c][c]
        for r in range(c + 1, size):
            factor = rows[r][c] / pivot
            if factor:
                rows[r] = [x - factor * y for x, y in zip(rows[r], rows[c])]
    coef = [Fraction(0)] * size
    for r in range(size - 1, -1, -1):
        coef[r] = (rows[r][size] - sum(rows[r][q] * coef[q] for q in range(r + 1, size))) / rows[r][r]
    v0 = [value(g, 0) for g in basis]
    v2 = [value(g, 0) for g in second]
    edge = [value(g, 1) for g in second]

    def evaluate(fx, fy):
        return sum(c * sum(fx[a] * fy[b] for a, b in columns(m, n)) for c, (m, n) in zip(coef, pairs))

    w, wxx, wyy = evaluate(v0, v0), evaluate(v2, v0), evaluate(v0, v2)
    return float(w / 16), float(-(wxx + nu * wyy) / 4), float(-evaluate(edge, v0) / 4)



def calculate(scratch):
    """Run the public functions on the synthetic inputs."""
    kit.check_scratch(scratch)
    from digitalmodel.fea.mesh_machine.schema import PlateCase
    from digitalmodel.structural.plate_capacity.elastic_bending import (
        clamped_square, simply_supported_square,
    )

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
    bp = INPUTS["bending_square_plate"]

    def plate(support, width=bp["a_mm"], nu=m["nu"]):
        return PlateCase(
            length={"value": bp["a_mm"], "unit": "mm"}, width={"value": width, "unit": "mm"},
            design_thickness={"value": bp["t_mm"], "unit": "mm"},
            youngs_modulus={"value": m["E_MPa"], "unit": "MPa"}, poissons_ratio=nu,
            support=support, pressure={"value": bp["q_MPa"], "unit": "MPa"})

    alpha, beta = navier_square(nu=m["nu"])
    g_alpha, g_beta, g_edge = galerkin_clamped_square(nu=Fraction(str(m["nu"])))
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
        "bending_simply_supported": dataclasses.asdict(simply_supported_square(plate("simply_supported"))),
        "bending_clamped": dataclasses.asdict(clamped_square(plate("clamped"))),
        "navier_terms": NAVIER_TERMS,
        "navier_alpha": alpha,
        "navier_beta": beta,
        "galerkin_terms": GALERKIN_TERMS,
        "galerkin_alpha": g_alpha,
        "galerkin_beta": g_beta,
        "galerkin_edge": g_edge,
        "refusals": {
            "non_square": _refuses(simply_supported_square, plate("simply_supported", width=600.0)),
            "nu_0_25": _refuses(simply_supported_square, plate("simply_supported", nu=0.25)),
            "support_mismatch": _refuses(simply_supported_square, plate("clamped")),
        },
    })


def _refuses(function, case):
    """True if the bending helper raises ValueError for the case."""
    try:
        function(case)
    except ValueError:
        return True
    return False


def _refuses_bool(function):
    """F1 checks Python and NumPy boolean aspect ratios."""
    import numpy as np

    for flag in (True, False, np.bool_(True), np.bool_(False)):
        try:
            function(flag)
        except ValueError:
            continue
        return False
    return True


def sections(data):
    """The ten section bodies."""
    ss, cl = data["bending_simply_supported"], data["bending_clamped"]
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
        ("Square plate rigidity D", ss["rigidity_n_mm"], "N·mm", "[W, H4]"),
        ("Simply supported centre deflection w", ss["w_mm"], "mm", "[W, H4]"),
        ("Simply supported centre moment Mx = My", ss["mx_n_mm_per_mm"], "N·mm/mm", "[W, H4]"),
        ("Simply supported centre surface stress", ss["sigma_x_mpa"], "MPa", "[W, H4]"),
        ("Clamped centre deflection w", cl["w_mm"], "mm", "[W, H5]"),
        ("Clamped centre moment Mx = My", cl["mx_n_mm_per_mm"], "N·mm/mm", "[W, H5]"),
        ("Clamped centre surface stress", cl["sigma_x_mpa"], "MPa", "[W, H5]"),
        ("Clamped edge-midpoint moment Mx", cl["edge_mx_n_mm_per_mm"], "N·mm/mm", "[W, H5]"),
        ("Clamped edge-midpoint surface stress", cl["edge_sigma_x_mpa"], "MPa", "[W, H5]"),
        ("Navier series α (simply supported, ν 0.3)", data["navier_alpha"], "dimensionless", "[N]"),
        ("Navier series β (simply supported, ν 0.3)", data["navier_beta"], "dimensionless", "[N]"),
        ("Galerkin α (clamped, ν 0.3)", data["galerkin_alpha"], "dimensionless", "[G]"),
        ("Galerkin β, centre (clamped, ν 0.3)", data["galerkin_beta"], "dimensionless", "[G]"),
        ("Galerkin edge-midpoint coefficient (clamped)", data["galerkin_edge"], "dimensionless", "[G]"),
    ])
    inventory = kit.inventory(PACKAGE, [
        ("elastic_buckling", "E (any stress unit), ν, t and b (one length unit) → σ_cr in the unit of E"),
        ("classical_elastic_buckling", "a/b, optional m → k; E, ν, t, a, b → minimum σ_cr in the unit of E"),
        ("perry_robertson", "λ̄, η → σ/f_y; E, f_y, L/r, η → first-yield mean stress in the unit of f_y"),
        ("elastic_bending", "square PlateCase (ν 0.3, simply supported or clamped) → centre w, Mx, My, surface σ; clamped edge-midpoint Mx and σ"),
    ])
    lam = data["strut_reduced_slenderness"]
    s = 1 + 0.2 + lam**2
    root = (s**2 - 4 * lam**2) ** 0.5
    return [
        f"<p>The closed-form core of <code>structural/plate_capacity</code> reproduces independent hand values for a synthetic steel plate and strut: square-plate elastic buckling stress {data['square_sigma_cr_MPa']:.3f} MPa with k = 4 [H1]; a 2000 × 800 mm plate governed by m = 3 half-waves with k = {data['k_min']:.6f} and σ_cr = {data['rect_sigma_cr_MPa']:.3f} MPa [H2]; and a pinned strut at L/r = 80 and η = 0.2 reaching first yield at {data['strut_stress_MPa']:.3f} MPa, {data['strut_strength_ratio']:.6f} of f_y [H3]. Revision C adds <code>elastic_bending</code>: an 800 mm square plate, t = 12.000 mm, under 0.02 MPa deflects {ss['w_mm']:.6f} mm at the centre with a centre surface stress of {ss['sigma_x_mpa']:.6f} MPa when simply supported [H4], and {cl['w_mm']:.6f} mm with {cl['sigma_x_mpa']:.3f} MPa at the centre and {cl['edge_sigma_x_mpa']:.3f} MPa at the edge midpoint when clamped [H5]. The rounded simply supported coefficients 0.00406 and 0.0479 lie within half a unit of their last digit of a Navier double series ({data['navier_alpha']:.7f} and {data['navier_beta']:.6f}) [N]. Revision D checks the clamped coefficients against a Ritz-Galerkin solution [G]: the edge coefficient −0.0513 agrees with {data['galerkin_edge']:.6f} to its stated digits, but the centre moment coefficient 0.0231 is {100 * (0.0231 / data['galerkin_beta'] - 1):.2f} % above the Galerkin {data['galerkin_beta']:.6f} and α 0.00126 is {100 * (1 - 0.00126 / data['galerkin_alpha']):.2f} % below {data['galerkin_alpha']:.7f} (open finding F3). No defect changes a reported value. The F1 checks refuse Python booleans (revision B) and NumPy booleans (revision D.1). <code>plate_buckling_coefficient(True)</code> raises ValueError (refused: {data['f1_boolean_aspect_refused']}). Open finding F2: the legacy calculators of the package are not covered. Clause conformance is NOT_EVALUATED.</p>",
        f"<p>Reviewed source revision: <code>{SPEC.reviewed_revision}</code>. The package holds three closed-form modules with their own tests, the small-deflection bending coefficients in <code>elastic_bending</code> (which take a mesh-machine <code>PlateCase</code>) and a set of legacy calculators (<code>plateBucklingCal_*</code>, <code>PlateBuckling_212</code>, <code>StiffnerBuckling_Cal</code>, <code>calculations</code>, <code>DataProvision</code>). Revisions A and B cover the three closed-form modules; revision C adds <code>elastic_bending</code>. The legacy calculators are follow-ups (F2).</p>{inventory}",
        "<p>All inputs are synthetic. Steel properties are typical values, not a grade specification.</p>"
        + kit.table(["Input", "Value and units", "Basis"], [
            ("Material", "E 210 000 MPa, ν 0.3, f_y 355 MPa", "Synthetic"),
            ("Square plate", "b 800 mm, t 12.000 mm", "Synthetic"),
            ("Rectangular plate", "a 2000 mm (load direction), b 800 mm, t 12.000 mm", "Synthetic"),
            ("Pinned strut", "L/r 80, η = e₀c/r² 0.2", "Synthetic"),
            ("Bending square plate", "a = b 800 mm, t 12.000 mm, q 0.02 MPa, simply supported and clamped", "Synthetic"),
        ], "Table 3.1. Synthetic inputs."),
        "<p>[E] Square plate simply supported on four edges under uniform uniaxial compression: σ_cr = k π² E/(12(1 − ν²)) (t/b)², k = 4. [C] Rectangular plate with r = a/b: k(r, m) = (m/r + r/m)² for m half-waves along the load and one across; the governing m is floor(r) or floor(r) + 1 (1 for r ≤ 1), the lower on a tie; σ_cr = σ_cr,square(b) × k/4. Adjacent modes exchange at r² = m(m + 1). [P] Perry-Robertson first yield of a bowed pinned strut: λ̄ = (L/r)/π × √(f_y/E); with s = 1 + η + λ̄², σ/f_y = 2/(s + √(s² − 4λ̄²)), the smaller root of λ̄²q² − s q + 1 = 0. All three are elastic, perfect-plate or first-yield models; none applies a resistance factor.</p>"
        f"<p>[W] Small-deflection Kirchhoff bending of an isotropic square plate a × a under uniform pressure q: D = E t³/(12(1 − ν²)); centre w = α q a⁴/D and Mx = My = β q a² (equal by symmetry); surface stress σ = 6M/t² on the +z face, opposite on the −z face. The module holds rounded coefficients for ν = 0.3 only: simply supported α 0.00406, β 0.0479 (cited to NASA TM-100928, Tables I–II); clamped α 0.00126, β 0.0231 and edge-midpoint Mx = −0.0513 q a² (cited to the ADINA Verification Manual, problem A.25). It refuses a non-square plate, ν other than 0.3 and a support that does not match the helper. [N] The simply supported centre coefficients from the Navier double series over odd m and n: α = 16/π⁶ Σ (−1)^((m+n)/2−1)/(mn(m² + n²)²) and β = 16/π⁴ Σ (−1)^((m+n)/2−1)(m² + ν n²)/(mn(m² + n²)²), summed to m, n &lt; {data['navier_terms']} in the builder, independent of the package. [G] The clamped coefficients from a Ritz-Galerkin solution on the square [−1, 1]² with the clamped, doubly symmetric basis (1 − x²)² x²ⁱ (1 − y²)² y²ʲ, i, j &lt; {data['galerkin_terms']}, and D = q = 1. Integrals and the solve are exact rational arithmetic, so the result does not depend on the platform; the symmetry c_ij = c_ji reduces the unknowns. On a clamped edge the Gaussian-curvature energy term integrates to zero, so the stiffness is ∫∫ ∇²φₖ ∇²φₗ dx dy and the load ∫∫ φₖ dx dy. Then α = w(0, 0)/16, β = −(w_xx + ν w_yy)(0, 0)/4 and the edge coefficient −w_xx(1, 0)/4 (w_yy = 0 along a clamped edge), for a = 2. Evaluated in the builder and, separately, in the report test; independent of the package.</p>",
        f"<p>[H1] π² × 210 000/(12 × 0.91) = 189 800.085 MPa; (12/800)² = 2.25 × 10⁻⁴; σ_cr = 4 × 189 800.085 × 2.25 × 10⁻⁴ = {data['square_sigma_cr_MPa']:.3f} MPa.</p>"
        f"<p>[H2] r = 2000/800 = 2.5, between √6 = 2.449 and √12 = 3.464, so m = 3. k(2) = (0.8 + 1.25)² = 4.2025; k(3) = (1.2 + 0.833333)² = {data['k_m3']:.6f}. σ_cr = {data['square_sigma_cr_MPa']:.3f} × {data['k_m3']:.6f}/4 = {data['rect_sigma_cr_MPa']:.3f} MPa. At r = √6 both modes give k = 4.166667 and the lower, m = 2, is returned.</p>"
        f"<p>[H3] λ̄ = 80/π × √(355/210 000) = {lam:.6f}; λ̄² = {lam**2:.6f}; s = {s:.6f}; √(s² − 4λ̄²) = {root:.6f}; σ/f_y = 2/({s:.6f} + {root:.6f}) = {data['strut_strength_ratio']:.6f}; σ = 355 × {data['strut_strength_ratio']:.6f} = {data['strut_stress_MPa']:.3f} MPa. Check: the fibre stress σ[1 + η/(1 − σ/σ_E)] with σ_E = f_y/λ̄² returns f_y.</p>"
        f"<p>[H4] D = 210 000 × 12³/(12 × 0.91) = 362 880 000/10.92 = {ss['rigidity_n_mm']:,.3f} N·mm".replace(",", " ") + f". q a⁴ = 0.02 × 800⁴ = 8.192 × 10⁹ N·mm²; w = 0.00406 × 8.192 × 10⁹/D = {ss['w_mm']:.6f} mm (w/t = {ss['w_over_t']:.6f}, a/t = {ss['a_over_t']:.3f}). q a² = 12 800 N; Mx = My = 0.0479 × 12 800 = {ss['mx_n_mm_per_mm']:.3f} N·mm/mm; σ = 6 × {ss['mx_n_mm_per_mm']:.3f}/144 = {ss['sigma_x_mpa']:.6f} MPa. The simply supported helper returns no edge moment.</p>"
        f"<p>[H5] Clamped, same D: w = 0.00126 × 8.192 × 10⁹/D = {cl['w_mm']:.6f} mm; Mx = My = 0.0231 × 12 800 = {cl['mx_n_mm_per_mm']:.3f} N·mm/mm, σ = 6 × {cl['mx_n_mm_per_mm']:.3f}/144 = {cl['sigma_x_mpa']:.3f} MPa; edge Mx = −0.0513 × 12 800 = {cl['edge_mx_n_mm_per_mm']:.3f} N·mm/mm, σ = 6 × ({cl['edge_mx_n_mm_per_mm']:.3f})/144 = {cl['edge_sigma_x_mpa']:.3f} MPa (hogging: tension on the −z face).</p>"
        f"<p>[N] The series gives α = {data['navier_alpha']:.9f} and β = {data['navier_beta']:.9f}. |α − 0.00406| = {abs(data['navier_alpha'] - 0.00406):.2e} &lt; 5 × 10⁻⁶ and |β − 0.0479| = {abs(data['navier_beta'] - 0.0479):.2e} &lt; 5 × 10⁻⁵, so the module's rounding of the simply supported coefficients is consistent with the series to its stated digits. The deflection series converges fast; the moment series converges slowly. Summed to 200 and to 400 odd terms per direction, β changes by 1.1 × 10⁻⁹ (2.4 × 10⁻⁸ of β), far inside the 5 × 10⁻⁵ rounding band.</p>"
        f"<p>[G] With {data['galerkin_terms']} × {data['galerkin_terms']} terms: α = {data['galerkin_alpha']:.9f}, β = {data['galerkin_beta']:.9f} and the edge coefficient {data['galerkin_edge']:.9f}. The report test also solves with 10 × 10 terms: α changes by less than 1 × 10⁻¹¹, β by less than 1 × 10⁻⁸ and the edge coefficient by less than 2 × 10⁻⁶ (the edge moment converges slowest). |edge + 0.0513| = {abs(data['galerkin_edge'] + 0.0513):.2e} &lt; 5 × 10⁻⁵, so the module's edge coefficient is consistent with G to its stated digits. |α − 0.00126| = {abs(data['galerkin_alpha'] - 0.00126):.2e} and |β − 0.0231| = {abs(data['galerkin_beta'] - 0.0231):.2e} exceed half a unit of the last digit (5 × 10⁻⁶ and 5 × 10⁻⁵); G rounds to α 0.00127 and β 0.0229 (F3).</p>",
        "<p>The report test [Q] compares the delivered results and a fresh run with H1 to H5 at relative tolerance 1e-12, recomputes the Navier series [N] and the Galerkin solution [G] with its own code, and checks the three refusals of <code>elastic_bending</code>. A negative control regenerates a consistent report with a wrong strut stress and requires the hand checks to fail. Two clean builds must give identical bytes, and every manifest digest is read back. The module tests [T] cover input refusal, mode transitions and limits; the mesh-machine test [M] checks <code>elastic_bending</code> on its own 1000 mm plate.</p>",
        "<p>Every cell is formatted from the canonical results; values carry 13 significant digits in <a href=\"results.json\">results.json</a>.</p>"
        + kit.table(["Quantity", "Value", "Unit", "Source"], numbers, "Table 7.1. Numbers in this report with their sources (section 10)."),
        "<p>F1 (revisions B and D.1). In revision A the input checks used <code>isfinite</code> and sign tests only, so <code>True</code> and <code>False</code> passed as 1 and 0: <code>plate_buckling_coefficient(True)</code> returned 4.0 and <code>perry_robertson_stress</code> accepted boolean modulus, yield strength and slenderness. Revision B rejected Python booleans. Revision D.1 extends the refusal to NumPy boolean scalars, including a false imperfection parameter previously treated as zero [B].</p>"
        "<p>F2 (open). The legacy calculators (<code>plateBucklingCal_G</code> to <code>_K</code>, <code>PlateBuckling_212</code>, <code>StiffnerBuckling_Cal</code>, <code>calculations</code>, <code>DataProvision</code>) are not reviewed here. Their results are not established by this report.</p>"
        "<p>Revision C review of <code>elastic_bending</code>: no defect needing a code change. The refusals hold for a non-square plate, ν = 0.25 and a clamped case given to the simply supported helper. The coefficients are fixed at ν = 0.3 by an exact float comparison, so a ν read as 0.30000000000000004 is refused; this is recorded, not changed. The values of NASA TM-100928 Tables I–II and ADINA A.25 were not read for this report; the simply supported coefficients are checked against the series [N], and revision D checks the clamped coefficients against the Galerkin solution [G].</p>"
        "<p>F3 (open, revision D). The clamped centre coefficients do not round from the converged Galerkin solution [G]: the module's β 0.0231 gives a centre moment and surface stress 0.85 % above G, and its α 0.00126 a centre deflection 0.42 % below G. The edge-midpoint coefficient −0.0513, which governs the clamped surface stress, agrees with G. The cited source values (ADINA A.25) were not read for this report, so whether the rounding came from that source or from PR #5585 is not established. No code change is made here: replacing the coefficients changes the mesh-machine reference values [M] and needs the owner's choice of the cited basis.</p>"
        "<p>NOT_EVALUATED: large-deflection (membrane) response and its w/t limit, transverse shear of thick plates, plasticity, imperfections and residual stress of the plate routes; DNV-RP-C201 or other code conformance; the bow and its calibration in the strut (the caller supplies η); physical validation.</p>",
        "<p>The next revision should resolve F3 against the cited source, and then extend the report to the legacy calculators one at a time (F2).</p>",
        f"<ul><li>[E] {kit.source_link(PACKAGE + '/elastic_buckling.py')}: square plate; MIT OpenCourseWare 2.080J (Fall 2013), Lecture 11, Eqs. 11.15–11.16 and Lecture 4, Eq. 4.60, as cited in the module.</li>"
        f"<li>[C] {kit.source_link(PACKAGE + '/classical_elastic_buckling.py')}: rectangular plate; MIT 2.080J (Fall 2013), Lecture 11, Section 11.2, Eqs. 11.11–11.17, as cited in the module.</li>"
        f"<li>[P] {kit.source_link(PACKAGE + '/perry_robertson.py')}: first-yield strut; <em>Aerospace Structures</em> (2022), section 11.4, Eqs. 11.77 and 11.83–11.85, as cited in the module (page not established).</li>"
        f"<li>[W] {kit.source_link(PACKAGE + '/elastic_bending.py')}: square-plate bending coefficients; NASA TM-100928 (1988), Tables I–II and the ADINA Verification Manual, problem A.25, as cited in the module (values not read for this report).</li>"
        "<li>[N] Navier double-series solution of the simply supported rectangular plate under uniform load, evaluated in the builder and, separately, in the report test.</li>"
        "<li>[G] Ritz-Galerkin solution of the clamped square plate under uniform load (section 4), evaluated in the builder and, separately, in the report test.</li>"
        f"<li>[M] {kit.source_link('tests/structural/mesh_machine/test_supported_square.py')}: mesh-machine hand solution of <code>elastic_bending</code>.</li>"
        f"<li>[T] {kit.source_link('tests/structural/plate_capacity/test_elastic_buckling.py')}, {kit.source_link('tests/structural/plate_capacity/test_classical_elastic_buckling.py')}, {kit.source_link('tests/structural/plate_capacity/test_perry_robertson.py')}: module tests.</li>"
        f"<li>[B] {kit.source_link('tests/structural/plate_capacity/test_plate_capacity_bool_inputs.py')}: F1 boolean refusals.</li>"
        f"<li>[Q] {kit.source_link(SPEC.report_test)}: hand checks, negative control, links and byte rebuild.</li>"
        "<li>[H1] to [H5]: hand calculations in section 5.</li></ul>",
    ]


def build(scratch, output_dir):
    """Write the five deliverables."""
    data = calculate(scratch)
    kit.build(SPEC, data, sections(data), output_dir)


if __name__ == "__main__":
    kit.main(build, __doc__)
