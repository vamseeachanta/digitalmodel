"""Independent reference cases for the pipe tools of the public MCP server.

Every expected value below is computed here from a published closed form or
taken from a published worked example. None is copied from the tool, from its
digitalmodel port or from a captured response. The note of each case shows the
calculation; ``SOURCES`` names where each formula is published.

Inputs use the public MCP argument names and units. Outputs are compared with
the field of the same name in the tool result. A case whose expected outcome is
``REFUSED`` passes when the tool refuses the input.
"""

from __future__ import annotations

import math
from math import cos, exp, log, pi, radians, sin, sqrt
from numbers import Real

REFUSED = "REFUSED"
# aceengineer-website issue: ovality_collapse uses SMYS where DNV uses f_y = (SMYS - f_y,temp)
# alpha_U, which is 0.96 SMYS for the case assumed here (no temperature de-rating, alpha_U 0.96).
OVALITY_ISSUE = 510
ABSENT = "absent"

# Formula sources and whether two independent public sources confirmed each value.
# "assumed" marks a value that only one acceptable public source (or none) states.
# Standards are cited by clause; no standard text is reproduced. Sources:
#   BSEE-S  https://bsee.gov/sites/bsee.gov/files/smithoverheads.pdf (Smith 1999, RP 1111 3rd-ed. draft)
#   BSEE-R  https://www.bsee.gov/sites/bsee.gov/files/tap-technical-assessment-program/321ae.pdf
#   ORC     https://www.orcina.com/webhelp/OrcaFlex/Content/html/Codechecks,APIRP1111.htm
#   BSEE-2  https://www.bsee.gov/sites/bsee.gov/files/bsee-interim-document/reports/7-paul-stanton-api-standard-2rdc.pdf
#   IST     https://fenix.tecnico.ulisboa.pt/downloadFile/1689244997255723/resumo.pdf
#   UKM     https://www.ukm.my/jkukm/wp-content/uploads/2022/3406/14.pdf
#   PAT     https://patents.google.com/patent/US7234492B2/en
#   DNV13   https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2013-10/OS-F101.pdf (also the 2000 and 2007 PDFs)
#   TVB     https://www.phase-trans.msm.cam.ac.uk/2005/LINK/192.pdf (external collapse only)
#   SD      https://www.sciencedirect.com/science/article/pii/S2468013318300809 (subsea reliability study, Eqs. 3-7)
#   KTH     https://www.diva-portal.org/smash/get/diva2:857656/FULLTEXT01.pdf
#   CFR     https://www.law.cornell.edu/cfr/text/49/195.106 (49 CFR 195.106(a), no T);
#           https://www.law.cornell.edu/cfr/text/49/192.105 (also 192.111, 192.115);
#           https://www.law.cornell.edu/cfr/text/30/250.1002 (30 CFR 250.1002(a), with T, refers to B31.8)
#   IJFMR   https://www.ijfmr.com/papers/2024/2/15170.pdf
#   OSX     https://openstax.org/books/university-physics-volume-2/pages/1-3-thermal-expansion
#   OSX1    https://openstax.org/books/university-physics-volume-1/pages/14-1-fluids-density-and-pressure
#   OLT     https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linetheory%2CHydrodynamicandaerodynamicloads.htm
#   MIT     https://ocw.mit.edu/courses/2-22-design-principles-for-ocean-vehicles-13-42-spring-2005/a959b94966e7bb83c36ae24f730048ca_r13_morrison.pdf
#   UT      http://caee.webhost.utexas.edu/prof/kinnas/ce358/oenotes/added_mass22.pdf
#   JIC     https://www.plumettaz.com/0/1C9A95FF7E90B2BDC12589E8002B95D4/$FILE/Jicable%202023%20Pulling%20calculations.pdf
#   DOIT    https://www.doitpoms.ac.uk/tlplib/beam_bending/printall.php
#   NIST    https://physics.nist.gov/cgi-bin/cuu/Value?gn
SOURCES = {
    "api1111-burst": "API RP 1111 (2009) 4.3.1. 0.45 (S+U) ln(D/Di): BSEE-S, ORC, BSEE-2. 0.90 (S+U) t/(D-t): "
    "BSEE-S only (assumed). Form switch at D/t = 15: assumed. f_d 0.90: BSEE-S (assumed); 0.75 riser: "
    "assumed. Design 0.80 test: BSEE-S, IST. Incidental 0.90 test: IST (assumed)",
    "bsee-smith-1999": "Published worked example, BSEE-S: 24 in x 0.50 in, 60/75 ksi",
    "api1111-collapse": "API RP 1111 (2009) 4.3.2.1. P_y, P_e, P_c: BSEE-R, ORC. f_o 0.7 "
    "seamless or ERW / 0.6 cold-expanded: BSEE-R PDF p. 33 only (assumed); UKM Table 4 gives 0.7 for "
    "collapse (and 0.8 for propagation) but not the 0.6",
    "api1111-combined": "API RP 1111 (2009) 4.3.1.2 Eq. (8). Formula and T_y: BSEE-S, "
    "ORC Eq. 8 (which takes the allowable load factor as a variable). Factors 0.90 operational, 0.96 "
    "extreme and 0.96 hydrotest: BSEE-S slide 16 only (assumed)",
    "api1111-bending": "API RP 1111 (2009) 4.3.2.2 Eq. (13). eps_b = t/2D, g = 1/(1+20 delta), delta: BSEE-R, "
    "ORC, KTH. Safety factor applied to the strain term: ORC (assumed). D/t <= 50 limit: assumed",
    "api1111-propagation": "API RP 1111 (2009) 4.3.2.3 Eq. (18). 24 SMYS: PAT, UKM. Exponent 2.4: PAT "
    "(assumed). f_p 0.80: UKM (assumed)",
    "dnv-f101-containment": "DNV-OS-F101 (2013) Sec. 5. p_b form and f_cb: DNV13, SD Eqs. 3-7. "
    "alpha_U 0.96, gamma_m 1.15, gamma_inc 1.10, gamma_SC 1.138: DNV13, SD. Wall t1 after fabrication "
    "tolerance and corrosion allowance: DNV13 only (assumed). gamma_SC 1.046/1.308 and low-class test "
    "1.03: DNV13 only (assumed). Assumed material case: no temperature de-rating unless given, "
    "alpha_U 0.96 (TVB explains how material qualification sets alpha_U)",
    "dnv-f101-collapse": "DNV-OS-F101 (2013) Sec. 5 D400, cubic (Eq. 5.11 in 2013, 5.10 in 2007), p_el, p_p = "
    "f_y alpha_fab 2t/D, f_0: DNV13, KTH, TVB. f_y = (SMYS - f_y,temp) alpha_U (Eq. 5.4), 0.96 SMYS "
    "for the assumed case of no de-rating and alpha_U 0.96: DNV13 only (assumed)",
    "asme-b31": "B31.4 form t = PD/(2 F E S): 49 CFR 195.106(a) (CFR). 30 CFR 250.1002(a) "
    "carries the factor T and refers to B31.8, so it matches this form only at T = 1. B31.3 Eq. (3a): "
    "IJFMR and one other secondary source. B31.1 t_m = PD/(2(SEW + Py)) + A: assumed",
    "cfr-192-105": "49 CFR 192.105 P = (2St/D) F E T, class 3 F 0.50 (192.111), T 0.967 at "
    "300 F (192.115), and 30 CFR 250.1002(a), which also carries T (CFR): the B31.8 form",
    "archimedes": "Archimedes' principle; g = 9.81 is the stated constant of the tool and of DNV-RP-F109 1.5 "
    "(assumed)",
    "bend-strain": "Beam bending, extreme-fibre strain D / (2R): DOIT and beam theory texts",
    "openstax-thermal": "OSX 1.3 Eq. (1.2) and Example 1.2, the Golden Gate bridge (1275 m, 12e-6 /C, "
    "55 C: 1275 x 0.000012 x 55 = 0.8415 m, printed as 0.84 m to two figures); "
    "HyperPhysics",
    "openstax-pressure": "OSX1 14.1 Eq. (14.4) and Example 14.1 (dam, 40.0 m, 1000 kg/m3, 9.80: 3.92e5 Pa); "
    "HyperPhysics (rho g h)",
    "morison": "Morison horizontal drag and inertia: MIT 13.42 Eq. 1.1, UT. Lift per metre "
    "0.5 rho C_L D U^2, always upward: OLT (parallel-line lift) only (assumed)",
    "capstan": "Capstan T = T0 exp(mu theta): MIT 2.141 note, JIC. Rough incline T0 + wL(sin + mu cos): JIC; "
    "force balance in any statics text",
    "string-ode": "String sliding on a rough arc, dT/ds = w sin(phi) + mu |T/R - w cos(phi)|, integrated "
    "numerically; reduces to the capstan relation for w = 0",
    "psi": "1 psi = 0.45359237 kg x 9.80665 m/s2 / (0.0254 m)^2; g_n exact: NIST, BIPM 1901",
}
CASES: list[dict] = []


def case(
    tool,
    name,
    kind,
    args,
    expected,
    note,
    source,
    tol=1e-9,
    gap=None,
    engine_gap=None,
    interface_only=False,
    engine_expected=None,
):
    """Register one case. kind is typical, limit, nonlinear or unusual.

    gap and engine_gap are the numbers of the issues that record a failure of the tool or
    of its digitalmodel function. interface_only marks a check of a tool input rule that
    the digitalmodel function does not have, so the engine replay skips it. engine_expected
    holds extra independent values judged only in the function replay, for a case whose tool
    fields (such as a yes/no verdict) the function does not return.
    """
    assert kind in ("typical", "limit", "nonlinear", "unusual"), kind
    assert source in SOURCES, source
    CASES.append(
        dict(
            tool=tool,
            case=name,
            kind=kind,
            args=args,
            expected=expected,
            note=note,
            source=source,
            tol=tol,
            gap=gap,
            engine_gap=engine_gap,
            interface_only=interface_only,
            engine_expected=engine_expected,
        )
    )
    assert not set(engine_expected or {}) & set(expected if expected != REFUSED else {})


def _finite(**values):
    for name, value in values.items():
        if (
            isinstance(value, bool)
            or not isinstance(value, Real)
            or not math.isfinite(value)
        ):
            raise ValueError(f"{name} must be a finite number")


def _nonnegative(**values):
    _finite(**values)
    for name, value in values.items():
        if value < 0:
            raise ValueError(f"{name} must be nonnegative")


def _positive(**values):
    _finite(**values)
    for name, value in values.items():
        if value <= 0:
            raise ValueError(f"{name} must be positive")


def _pipe(d, t, s):
    _positive(diameter=d, wall=t, yield_strength=s)
    if 2 * t >= d:
        raise ValueError("pipe bore must be positive")


def grade(u):
    _nonnegative(utilisation=u)
    return "PASS" if u <= 1 else "FAIL"


# ---------------------------------------------------------------------------
# API RP 1111 pipe pressure screens
# ---------------------------------------------------------------------------


def burst(d, t, s, u):
    """p_b = 0.90 (S+U) t/(D-t) for D/t > 15, 0.45 (S+U) ln(D/Di) for D/t <= 15."""
    _pipe(d, t, s)
    _positive(tensile_strength=u)
    if d / t > 15:
        return 0.90 * (s + u) * t / (d - t)
    return 0.45 * (s + u) * log(d / (d - 2 * t))


X65 = dict(
    smys_mpa=450, smts_mpa=535
)  # chosen inputs, ISO 3183 L450 / X65 PSL 2 minima
PIPE = dict(outside_diameter_m=0.3239, wall_thickness_m=0.0159)

pb_a = burst(0.3239, 0.0159, 450, 535)
case(
    "pipe_burst",
    "thin_wall",
    "typical",
    PIPE | X65,
    dict(burst_pressure_mpa=pb_a, form="thin_wall"),
    f"D/t = 20.37 > 15: 0.90 x 985 x 0.0159 / 0.3080 = {pb_a:.6f} MPa",
    "api1111-burst",
)
pb_thick = burst(0.1683, 0.0183, 450, 535)
case(
    "pipe_burst",
    "thick_wall",
    "nonlinear",
    dict(outside_diameter_m=0.1683, wall_thickness_m=0.0183) | X65,
    dict(burst_pressure_mpa=pb_thick, form="thick_wall"),
    f"D/t = 9.20 <= 15: 0.45 x 985 x ln(0.1683 / 0.1317) = {pb_thick:.6f} MPa",
    "api1111-burst",
)
# D and t exact in binary, so D/t is exactly 15 and the thick-wall form applies.
pb_15 = 0.45 * 985 * log(0.9375 / 0.8125)
case(
    "pipe_burst",
    "d_over_t_15",
    "limit",
    dict(outside_diameter_m=0.9375, wall_thickness_m=0.0625) | X65,
    dict(burst_pressure_mpa=pb_15, form="thick_wall", d_over_t=15.0),
    f"D/t = 15 exactly, thick form: 0.45 x 985 x ln(0.9375 / 0.8125) = {pb_15:.6f} MPa "
    f"(thin form would give {0.9 * 985 / 14:.6f})",
    "api1111-burst",
)
# Published worked example: BSEE (R.J. Smith, 1999), 24 in x 0.50 in, 60 ksi / 75 ksi:
# P_b = 2585.1 psi, test 0.90 P_b = 2326.6 psi, design 0.80 x test = 1861.3 psi.
KSI = 6.894757293168361  # MPa per ksi (exact from lb, g_n and in)
case(
    "pipe_burst",
    "bsee_1999_example",
    "typical",
    dict(
        outside_diameter_m=24 * 0.0254,
        wall_thickness_m=0.5 * 0.0254,
        smys_mpa=60 * KSI,
        smts_mpa=75 * KSI,
        burst_design_factor=0.9,
        net_internal_pressure_mpa=0,
        pressure_type="design_pressure",
    ),
    dict(
        burst_pressure_mpa=2585.1 * KSI / 1000,
        test_pressure_limit_mpa=2326.6 * KSI / 1000,
        design_pressure_limit_mpa=1861.3 * KSI / 1000,
    ),
    "Published example (BSEE overheads, Smith 1999, API RP 1111 3rd-edition draft): "
    "2585.1 / 2326.6 / 1861.3 psi, quoted to 0.1 psi",
    "bsee-smith-1999",
    tol=1e-4,
)
case(
    "pipe_burst",
    "design_pass",
    "typical",
    PIPE
    | X65
    | dict(
        burst_design_factor=0.90,
        net_internal_pressure_mpa=25.0,
        pressure_type="design_pressure",
    ),
    dict(
        allowable_pressure_mpa=0.8 * 0.9 * pb_a,
        test_pressure_limit_mpa=0.9 * pb_a,
        incidental_pressure_limit_mpa=0.9 * 0.9 * pb_a,
        utilisation=25.0 / (0.72 * pb_a),
        pass_fail=grade(25.0 / (0.72 * pb_a)),
    ),
    f"pipeline f_d 0.90, design 0.80 f_d p_b = {0.72 * pb_a:.6f} MPa; 25 / that = "
    f"{25.0 / (0.72 * pb_a):.6f}",
    "api1111-burst",
)
case(
    "pipe_burst",
    "riser_incidental_fail",
    "typical",
    PIPE
    | X65
    | dict(
        burst_design_factor=0.75,
        net_internal_pressure_mpa=32.0,
        pressure_type="incidental_pressure",
    ),
    dict(
        allowable_pressure_mpa=0.9 * 0.75 * pb_a,
        utilisation=32.0 / (0.675 * pb_a),
        pass_fail=grade(32.0 / (0.675 * pb_a)),
    ),
    f"riser f_d 0.75, incidental 0.90 f_d p_b = {0.675 * pb_a:.6f} MPa < 32",
    "api1111-burst",
)
case(
    "pipe_burst",
    "test_at_limit",
    "limit",
    dict(
        outside_diameter_m=0.403,
        wall_thickness_m=0.013,
        smys_mpa=415,
        smts_mpa=527,
        burst_design_factor=0.9,
        net_internal_pressure_mpa=25.434,
        pressure_type="hydrostatic_test",
    ),
    dict(
        burst_pressure_mpa=28.26,
        allowable_pressure_mpa=25.434,
        utilisation=1.0,
        pass_fail="PASS",
    ),
    "(D-t)/t = 30: p_b = 0.9 x 942 / 30 = 28.26 MPa; test limit 0.9 x 28.26 = 25.434 = "
    "applied, utilisation 1, inclusive PASS",
    "api1111-burst",
)
case(
    "pipe_burst",
    "zero_pressure_integers",
    "unusual",
    dict(
        outside_diameter_m=1,
        wall_thickness_m=0.025,
        smys_mpa=450,
        smts_mpa=535,
        burst_design_factor=1,
        net_internal_pressure_mpa=0,
        pressure_type="design_pressure",
    ),
    dict(
        burst_pressure_mpa=0.9 * 985 * 0.025 / 0.975, utilisation=0.0, pass_fail="PASS"
    ),
    "JSON integers for D, strengths, factor and pressure; zero pressure gives utilisation 0; "
    f"p_b = 0.9 x 985 x 0.025 / 0.975 = {0.9 * 985 * 0.025 / 0.975:.6f}",
    "api1111-burst",
)
case(
    "pipe_burst",
    "factor_without_type",
    "unusual",
    PIPE | X65 | dict(burst_design_factor=0.9),
    REFUSED,
    "A design factor alone cannot give a verdict; the tool states it has no defaults, "
    "so a partial set must be refused",
    "api1111-burst",
)


def collapse_parts(d, t, s, e=207000, nu=0.3):
    _pipe(d, t, s)
    _positive(modulus=e)
    _finite(poisson_ratio=nu)
    if not -1 < nu < 0.5:
        raise ValueError("invalid Poisson ratio")
    py = 2 * s * t / d
    pe = 2 * e * (t / d) ** 3 / (1 - nu**2)
    return py, pe, py * pe / sqrt(py**2 + pe**2)


STEEL = dict(youngs_modulus_mpa=207000, poisson_ratio=0.3)
py_a, pe_a, pc_a = collapse_parts(0.3239, 0.0159, 450)
RHO_G = 1025 * 9.81
case(
    "pipe_collapse",
    "typical",
    "typical",
    PIPE | dict(smys_mpa=450) | STEEL,
    dict(
        collapse_pressure_mpa=pc_a,
        yield_pressure_mpa=py_a,
        elastic_collapse_pressure_mpa=pe_a,
    ),
    f"P_y = 2 x 450 x 0.0159/0.3239 = {py_a:.5f}; P_e = 2 x 207000 x (t/D)^3 / 0.91 = "
    f"{pe_a:.5f}; P_c = P_y P_e / sqrt(P_y^2 + P_e^2) = {pc_a:.5f} MPa",
    "api1111-collapse",
)
py50, pe50, pc50 = collapse_parts(0.5, 0.01, 450)
case(
    "pipe_collapse",
    "thin_elastic",
    "nonlinear",
    dict(outside_diameter_m=0.5, wall_thickness_m=0.01, smys_mpa=450) | STEEL,
    dict(collapse_pressure_mpa=pc50, elastic_collapse_pressure_mpa=pe50),
    f"D/t = 50, elastic term governs: P_e = {pe50:.5f}, P_y = {py50:.3f}, P_c = {pc50:.5f}",
    "api1111-collapse",
)
py10, pe10, pc10 = collapse_parts(0.2, 0.02, 450)
case(
    "pipe_collapse",
    "thick_yield",
    "nonlinear",
    dict(outside_diameter_m=0.2, wall_thickness_m=0.02, smys_mpa=450) | STEEL,
    dict(collapse_pressure_mpa=pc10, yield_pressure_mpa=py10),
    f"D/t = 10, yield term governs: P_y = 90, P_e = {pe10:.3f}, P_c = {pc10:.5f}",
    "api1111-collapse",
)
pw1500 = RHO_G * 1500 / 1e6
case(
    "pipe_collapse",
    "seamless_1500m",
    "typical",
    PIPE
    | dict(smys_mpa=450)
    | STEEL
    | dict(manufacturing="seamless", water_depth_m=1500),
    dict(
        water_pressure_mpa=pw1500,
        allowable_pressure_mpa=0.7 * pc_a,
        utilisation=pw1500 / (0.7 * pc_a),
        pass_fail=grade(pw1500 / (0.7 * pc_a)),
    ),
    f"p_o = 1025 x 9.81 x 1500 Pa / 1e6 = {pw1500:.6f} MPa; f_o P_c = 0.7 x {pc_a:.4f}",
    "api1111-collapse",
)
case(
    "pipe_collapse",
    "dsaw_2500m",
    "typical",
    PIPE | dict(smys_mpa=450) | STEEL | dict(manufacturing="DSAW", water_depth_m=2500),
    dict(
        allowable_pressure_mpa=0.6 * pc_a,
        utilisation=RHO_G * 2500 / 1e6 / (0.6 * pc_a),
        pass_fail=grade(RHO_G * 2500 / 1e6 / (0.6 * pc_a)),
    ),
    f"DSAW f_o 0.6: {RHO_G * 2500 / 1e6:.6f} / (0.6 x {pc_a:.4f})",
    "api1111-collapse",
)
case(
    "pipe_collapse",
    "zero_depth",
    "limit",
    PIPE | dict(smys_mpa=450) | STEEL | dict(manufacturing="ERW", water_depth_m=0),
    dict(water_pressure_mpa=0.0, utilisation=0.0, pass_fail="PASS"),
    "At the surface the external head is zero",
    "api1111-collapse",
)
_, pe_e200, pc_e200 = collapse_parts(0.3239, 0.0159, 450, 200000, 0.29)
case(
    "pipe_collapse",
    "other_modulus",
    "unusual",
    PIPE | dict(smys_mpa=450, youngs_modulus_mpa=200000, poisson_ratio=0.29),
    dict(collapse_pressure_mpa=pc_e200, elastic_collapse_pressure_mpa=pe_e200),
    f"E = 200000 MPa and nu = 0.29 must be used when supplied: P_e = {pe_e200:.5f}",
    "api1111-collapse",
)


def combined(d, t, s, u, pi_, po, tension_kn, limit):
    _nonnegative(internal_pressure=pi_, external_pressure=po)
    _finite(tension=tension_kn)
    _positive(limit=limit)
    if pi_ < po:
        raise ValueError("net external pressure requires a collapse check")
    pb = burst(d, t, s, u)
    ty = s * 1e6 * pi * (d - t) * t / 1000  # kN
    ratio = sqrt(((pi_ - po) / pb) ** 2 + (tension_kn / ty) ** 2)
    return dict(
        burst_pressure_mpa=pb,
        yield_tension_kn=ty,
        combined_load_ratio=ratio,
        utilisation=ratio / limit,
        pass_fail=grade(ratio / limit),
    )


def loads(pi_, po, tension, condition):
    return (
        PIPE
        | X65
        | dict(
            internal_pressure_mpa=pi_,
            external_pressure_mpa=po,
            effective_tension_kn=tension,
            load_condition=condition,
        )
    )


c1 = combined(0.3239, 0.0159, 450, 535, 20, 5, 2000, 0.90)
case(
    "pipe_combined_loading",
    "operational",
    "typical",
    loads(20, 5, 2000, "operational"),
    c1,
    f"T_y = 450 MPa x pi x 0.3080 m x 0.0159 m = {c1['yield_tension_kn'] / 1000:.6f} MN "
    f"x 1000 = {c1['yield_tension_kn']:.3f} kN; "
    f"sqrt((15/{pb_a:.4f})^2 + (2000/T_y)^2) = {c1['combined_load_ratio']:.6f}; / 0.90",
    "api1111-combined",
)
c2 = combined(0.3239, 0.0159, 450, 535, 30, 2, 3000, 0.96)
case(
    "pipe_combined_loading",
    "extreme",
    "typical",
    loads(30, 2, 3000, "extreme"),
    c2,
    f"ratio {c2['combined_load_ratio']:.6f} / 0.96",
    "api1111-combined",
)
c3 = combined(0.3239, 0.0159, 450, 535, 40, 0, 500, 0.96)
case(
    "pipe_combined_loading",
    "hydrotest",
    "typical",
    loads(40, 0, 500, "hydrotest"),
    c3,
    f"ratio {c3['combined_load_ratio']:.6f} / 0.96",
    "api1111-combined",
)
case(
    "pipe_combined_loading",
    "pressure_at_limit",
    "limit",
    dict(
        outside_diameter_m=0.403,
        wall_thickness_m=0.013,
        smys_mpa=415,
        smts_mpa=527,
        internal_pressure_mpa=25.434,
        external_pressure_mpa=0,
        effective_tension_kn=0,
        load_condition="operational",
    ),
    dict(
        burst_pressure_mpa=28.26,
        combined_load_ratio=0.9,
        utilisation=1.0,
        pass_fail="PASS",
    ),
    "p_b = 28.26 MPa; 25.434 / 28.26 = 0.9 = limit; inclusive PASS",
    "api1111-combined",
)
cneg = combined(0.3239, 0.0159, 450, 535, 20, 5, 2000, 0.90)
case(
    "pipe_combined_loading",
    "compression",
    "unusual",
    loads(20, 5, -2000, "operational"),
    dict(utilisation=cneg["utilisation"], pass_fail=cneg["pass_fail"]),
    "Eq. (8) squares the tension term, so -2000 kN gives the same ratio as +2000 kN",
    "api1111-combined",
)
cth = combined(0.1683, 0.0183, 450, 535, 60, 10, 1500, 0.90)
case(
    "pipe_combined_loading",
    "thick_wall",
    "nonlinear",
    dict(outside_diameter_m=0.1683, wall_thickness_m=0.0183)
    | X65
    | dict(
        internal_pressure_mpa=60,
        external_pressure_mpa=10,
        effective_tension_kn=1500,
        load_condition="operational",
    ),
    cth,
    f"D/t <= 15: thick-wall p_b = {cth['burst_pressure_mpa']:.5f}; ratio "
    f"{cth['combined_load_ratio']:.6f}",
    "api1111-combined",
)
ctn = combined(0.3239, 0.0159, 450, 535, 10, 10, 6000, 0.90)
case(
    "pipe_combined_loading",
    "tension_only",
    "limit",
    loads(10, 10, 6000, "operational"),
    ctn,
    f"Zero net pressure: ratio = 6000 / T_y = {ctn['combined_load_ratio']:.6f}",
    "api1111-combined",
)


def bending(d, t, s, strain_pct, po, pi_, ovality_pct, fo, f):
    *_, pc = collapse_parts(d, t, s)
    if d / t > 50:
        raise ValueError("D/t exceeds the Equation (13) limit of 50")
    eb = t / (2 * d)
    _nonnegative(internal_pressure=pi_, external_pressure=po, ovality=ovality_pct)
    _finite(strain=strain_pct)
    _positive(collapse_factor=fo, bending_factor=f)
    g = 1 / (1 + 20 * ovality_pct / 100)
    lhs = f * abs(strain_pct) / 100 / eb + max(po - pi_, 0.0) / (fo * pc)
    return dict(
        utilisation=lhs / g,
        ovality_reduction_factor=g,
        collapse_pressure_mpa=pc,
        pure_bending_buckling_strain_percent=100 * eb,
        pass_fail=grade(lhs / g),
    )


def bend_args(strain, po, pi_, ov, man, cond, d=0.3239, t=0.0159):
    return dict(
        outside_diameter_m=d,
        wall_thickness_m=t,
        smys_mpa=450,
        bending_strain_percent=strain,
        external_pressure_mpa=po,
        internal_pressure_mpa=pi_,
        ovality_percent=ov,
        manufacturing=man,
        load_condition=cond,
    )


b1 = bending(0.3239, 0.0159, 450, 0.15, 5, 0, 0.5, 0.7, 3.33)
case(
    "pipe_bending_external_pressure",
    "installation",
    "typical",
    bend_args(0.15, 5, 0, 0.5, "seamless", "installation"),
    b1,
    f"f 3.33 x 0.0015 / (t/2D = {0.0159 / 0.6478:.6f}) + 5 / (0.7 P_c) = "
    f"{b1['utilisation'] * b1['ovality_reduction_factor']:.6f}; / g(0.005) = 1/1.1",
    "api1111-bending",
)
b2 = bending(0.3239, 0.0159, 450, 0.2, 10, 2, 1.0, 0.7, 2.0)
case(
    "pipe_bending_external_pressure",
    "in_place",
    "typical",
    bend_args(0.2, 10, 2, 1.0, "erw", "in_place"),
    b2,
    f"f 2.0, net 8 MPa, g = 1/1.2; utilisation {b2['utilisation']:.6f}",
    "api1111-bending",
)
b3 = bending(0.3239, 0.0159, 450, 0, 12, 0, 0.3, 0.6, 2.0)
case(
    "pipe_bending_external_pressure",
    "pressure_only_dsaw",
    "limit",
    bend_args(0, 12, 0, 0.3, "dsaw", "in_place"),
    b3,
    f"No bending: (12 / (0.6 P_c)) / g = {b3['utilisation']:.6f}",
    "api1111-bending",
)
b4 = bending(0.3239, 0.0159, 450, 0.3, 0, 0, 0, 0.7, 2.0)
case(
    "pipe_bending_external_pressure",
    "bending_only_round",
    "limit",
    bend_args(0.3, 0, 0, 0, "seamless", "in_place"),
    b4,
    f"No pressure, no ovality: 2 x 0.003 / {0.0159 / 0.6478:.6f} = {b4['utilisation']:.6f}",
    "api1111-bending",
)
b5 = bending(0.5, 0.01, 450, 0.05, 2, 0, 0.5, 0.7, 3.33)
case(
    "pipe_bending_external_pressure",
    "d_over_t_50",
    "limit",
    bend_args(0.05, 2, 0, 0.5, "seamless", "installation", d=0.5, t=0.01),
    b5,
    f"D/t = 50 is the stated limit and must be accepted; utilisation {b5['utilisation']:.6f}",
    "api1111-bending",
)
b6 = bending(0.3239, 0.0159, 450, 0.6, 8, 0, 2.0, 0.7, 2.0)
case(
    "pipe_bending_external_pressure",
    "high_strain_fail",
    "nonlinear",
    bend_args(0.6, 8, 0, 2.0, "seamless", "in_place"),
    b6,
    f"High strain and 2 % ovality, g = 1/1.4: utilisation {b6['utilisation']:.6f}",
    "api1111-bending",
)
case(
    "pipe_bending_external_pressure",
    "d_over_t_above_50",
    "unusual",
    bend_args(0.05, 2, 0, 0.5, "seamless", "installation", d=0.51, t=0.01),
    REFUSED,
    "D/t = 51 lies outside the validity of Eq. (13) that the tool and digitalmodel slay_bending_check state (D/t <= 50, assumed)",
    "api1111-bending",
)


def propagation(d, t, s, rho=1025.0):
    pp = 24 * s * (t / d) ** 2.4
    return pp, pp * 1e6 / (rho * 9.81), 0.8 * pp * 1e6 / (rho * 9.81)


pp_a, h_a, ha_a = propagation(0.3239, 0.0159, 450)
case(
    "propagating_buckle",
    "typical",
    "typical",
    PIPE | dict(smys_mpa=450),
    dict(
        propagating_buckle_pressure_mpa=pp_a,
        transition_water_depth_m=h_a,
        arrestor_pressure_limit_mpa=0.8 * pp_a,
        arrestor_water_depth_limit_m=ha_a,
    ),
    f"P_p = 24 x 450 x (0.0159/0.3239)^2.4 = {pp_a:.6f} MPa; h = P_p x 1e6 / (1025 x 9.81) = "
    f"{h_a:.4f} m; arrestor 0.80 P_p at {ha_a:.4f} m",
    "api1111-propagation",
)
case(
    "propagating_buckle",
    "shallow",
    "typical",
    PIPE | dict(smys_mpa=450, water_depth_m=100),
    dict(
        external_pressure_mpa=RHO_G * 100 / 1e6,
        depth_exceeds_arrestor_limit=False,
        depth_exceeds_transition=False,
        external_to_arrestor_limit_ratio=RHO_G * 100 / 1e6 / (0.8 * pp_a),
    ),
    f"100 m < {ha_a:.2f} m",
    "api1111-propagation",
)
mid = (ha_a + h_a) / 2
case(
    "propagating_buckle",
    "between_limits",
    "nonlinear",
    PIPE | dict(smys_mpa=450, water_depth_m=round(mid, 3)),
    dict(depth_exceeds_arrestor_limit=True, depth_exceeds_transition=False),
    f"{round(mid, 3)} m lies between the arrestor depth {ha_a:.6f} and the transition "
    f"depth {h_a:.6f} m; p_o = 1025 x 9.81 x {round(mid, 3)} Pa / 1e6 = "
    f"{RHO_G * round(mid, 3) / 1e6:.10f} MPa. The function returns the depths and p_o, "
    "not the yes/no verdicts, so the replay judges those three numbers",
    "api1111-propagation",
    engine_expected=dict(
        external_pressure_mpa=RHO_G * round(mid, 3) / 1e6,
        arrestor_water_depth_limit_m=ha_a,
        transition_water_depth_m=h_a,
    ),
)
case(
    "propagating_buckle",
    "deep",
    "typical",
    PIPE | dict(smys_mpa=450, water_depth_m=3000),
    dict(
        depth_exceeds_arrestor_limit=True,
        depth_exceeds_transition=True,
        external_to_propagating_ratio=RHO_G * 3000 / 1e6 / pp_a,
    ),
    f"3000 m beyond the transition depth {h_a:.6f} m; p_o = 1025 x 9.81 x 3000 Pa / 1e6 = "
    f"{RHO_G * 3000 / 1e6:.5f} MPa; / P_p {pp_a:.9f} = {RHO_G * 3000 / 1e6 / pp_a:.9f}. "
    "The replay judges p_o, P_p and the transition depth, which the function returns",
    "api1111-propagation",
    engine_expected=dict(
        external_pressure_mpa=RHO_G * 3000 / 1e6,
        propagating_buckle_pressure_mpa=pp_a,
        transition_water_depth_m=h_a,
    ),
)
pp_r, h_r, ha_r = propagation(0.3239, 0.0159, 450, 1030)
case(
    "propagating_buckle",
    "density_1030",
    "unusual",
    PIPE | dict(smys_mpa=450, seawater_density_kg_m3=1030),
    dict(transition_water_depth_m=h_r, arrestor_water_depth_limit_m=ha_r),
    f"Supplied density replaces the default: h = P_p x 1e6 / (1030 x 9.81) = {h_r:.4f} m",
    "api1111-propagation",
)
case(
    "propagating_buckle",
    "zero_depth",
    "limit",
    PIPE | dict(smys_mpa=450, water_depth_m=0),
    dict(external_pressure_mpa=0.0, depth_exceeds_arrestor_limit=False),
    "Zero depth, zero head",
    "api1111-propagation",
)
pp_t, h_t, _ = propagation(0.762, 0.0254, 448)
case(
    "propagating_buckle",
    "thin_d_over_t_30",
    "nonlinear",
    dict(outside_diameter_m=0.762, wall_thickness_m=0.0254, smys_mpa=448),
    dict(propagating_buckle_pressure_mpa=pp_t, transition_water_depth_m=h_t),
    f"30 in x 1 in, D/t = 30: P_p = 24 x 448 x 30^-2.4 = {pp_t:.6f} MPa",
    "api1111-propagation",
)


# ---------------------------------------------------------------------------
# DNV-OS-F101 screens
# ---------------------------------------------------------------------------

GAMMA_SC = dict(low=1.046, normal=1.138, high=1.308)


def containment(d, t, s, u, sc, tol=0.0, corr=0.0, derate=0.0, spt=1.03):
    fy = (s - derate) * 0.96
    fu = (u - derate) * 0.96
    fcb = min(fy, fu / 1.15)
    t1 = t * (1 - tol / 100) - corr
    if not 0 < t1 <= t < d / 2:
        raise ValueError("wall after deductions must be positive and within the pipe")
    pb = 2 * t1 / (d - t1) * fcb * 2 / sqrt(3)
    k = GAMMA_SC[sc] * (spt if sc == "low" else 1)
    return dict(
        burst_resistance_mpa=pb, maop_mpa=pb / (1.1 * 1.15 * k), t1_m=t1, f_cb_mpa=fcb
    )


cn = containment(0.3239, 0.0159, 450, 535, "normal")
case(
    "pipe_pressure_containment_dnv",
    "normal",
    "typical",
    PIPE | X65 | dict(safety_class="normal"),
    cn,
    f"f_cb = min(432, 513.6/1.15) = 432; p_b = 2 x 0.0159/0.3080 x 432 x 2/sqrt(3) = "
    f"{cn['burst_resistance_mpa']:.5f}; MAOP = p_b / (1.10 x 1.15 x 1.138) = {cn['maop_mpa']:.5f}",
    "dnv-f101-containment",
)
ch = containment(0.3239, 0.0159, 450, 535, "high", tol=12.5, corr=0.003)
case(
    "pipe_pressure_containment_dnv",
    "high_tol_corr",
    "typical",
    PIPE
    | X65
    | dict(
        safety_class="high", fabrication_tolerance_pct=12.5, corrosion_allowance_m=0.003
    ),
    ch,
    f"t1 = 0.0159 x 0.875 - 0.003 = {ch['t1_m']:.6f} m; MAOP = p_b / (1.1 x 1.15 x 1.308) = "
    f"{ch['maop_mpa']:.5f}",
    "dnv-f101-containment",
)
cl = containment(0.3239, 0.0159, 450, 535, "low")
case(
    "pipe_pressure_containment_dnv",
    "low_test_governs",
    "nonlinear",
    PIPE | X65 | dict(safety_class="low"),
    cl,
    f"Low class: system test 1.03 x incidental governs, k = 1.046 x 1.03 = 1.07738; "
    f"MAOP = {cl['maop_mpa']:.5f} (assumed: 1.03 from one source)",
    "dnv-f101-containment",
)
cu = containment(0.3239, 0.0159, 485, 535, "normal")
case(
    "pipe_pressure_containment_dnv",
    "tensile_governs",
    "nonlinear",
    PIPE | dict(smys_mpa=485, smts_mpa=535, safety_class="normal"),
    cu,
    f"f_y = 465.6 > f_u/1.15 = {0.96 * 535 / 1.15:.4f}, so f_cb switches to the tensile "
    f"term; MAOP {cu['maop_mpa']:.5f}",
    "dnv-f101-containment",
)
cd = containment(0.3239, 0.0159, 450, 535, "normal", derate=30)
case(
    "pipe_pressure_containment_dnv",
    "derated",
    "typical",
    PIPE | X65 | dict(safety_class="normal", temperature_derating_mpa=30),
    cd,
    f"f_y = (450 - 30) x 0.96 = 403.2; MAOP {cd['maop_mpa']:.5f}",
    "dnv-f101-containment",
)
p_d_within = math.floor(cn["maop_mpa"] * 1e6) / 1e6
case(
    "pipe_pressure_containment_dnv",
    "design_within",
    "limit",
    PIPE
    | X65
    | dict(
        safety_class="normal",
        design_pressure_mpa=p_d_within,
    ),
    dict(design_pressure_within_maop=True),
    f"p_d = MAOP rounded down to 1e-6 MPa = {p_d_within}, "
    f"{cn['maop_mpa'] - p_d_within:.6e} MPa below the MAOP {cn['maop_mpa']:.10f}. The function "
    "returns the MAOP, not the verdict; the replay judges the MAOP, whose tolerance "
    f"(1e-9 x MAOP = {1e-9 * cn['maop_mpa']:.1e} MPa) is below that margin, so a pass "
    "also puts p_d within the returned MAOP",
    "dnv-f101-containment",
    engine_expected=dict(maop_mpa=cn["maop_mpa"]),
)
assert 1e-9 * cn["maop_mpa"] < cn["maop_mpa"] - p_d_within
case(
    "pipe_pressure_containment_dnv",
    "wall_consumed",
    "unusual",
    PIPE | X65 | dict(safety_class="normal", corrosion_allowance_m=0.017),
    REFUSED,
    "Corrosion allowance 17 mm on a 15.9 mm wall leaves t1 < 0: no burst resistance exists, so refuse",
    "dnv-f101-containment",
)


def ovality_root(pel, pp, f0, d_over_t):
    """Smallest positive root of (p - pel)(p^2 - pp^2) = p pel pp f0 D/t, by Cardano/numpy-free
    trigonometric solution of the cubic p^3 - pel p^2 - (pp^2 + pel pp f0 D/t) p + pel pp^2 = 0."""
    if f0 == 0:
        return min(pel, pp)
    a, b, c = -pel, -(pp**2 + pel * pp * f0 * d_over_t), pel * pp**2
    q = (a * a - 3 * b) / 9
    r = (2 * a**3 - 9 * a * b + 27 * c) / 54
    theta = math.acos(r / sqrt(q**3))  # three real roots here: r^2 < q^3
    roots = [-2 * sqrt(q) * cos((theta + 2 * pi * k) / 3) - a / 3 for k in range(3)]
    return min(x for x in roots if x > 0)


def oval(d, t, s, f0, e=207000, nu=0.3):
    # Eq. (5.12): p_p = f_y alpha_fab 2t/D, with the characteristic yield strength of
    # Eq. (5.4), f_y = (SMYS - f_y,temp) alpha_U = 0.96 SMYS here (alpha_fab = 1, seamless).
    pel = 2 * e * (t / d) ** 3 / (1 - nu**2)
    pp = 0.96 * s * 2 * t / d
    return dict(
        collapse_pressure_mpa=ovality_root(pel, pp, f0, d / t),
        elastic_collapse_pressure_mpa=pel,
        plastic_collapse_pressure_mpa=pp,
    )


def oval_args(d, t, s, f0):
    return (
        dict(outside_diameter_m=d, wall_thickness_m=t, smys_mpa=s, ovality_fraction=f0)
        | STEEL
    )


for name, kind, d, t, f0, note in (
    ("typical", "typical", 0.3239, 0.0159, 0.005, "f_0 = 0.5 %, DNV minimum"),
    (
        "round",
        "limit",
        0.3239,
        0.0159,
        0.0,
        "f_0 = 0, a mathematical limit below the stated minimum 0.005: p_c = min(p_el, p_p)",
    ),
    ("max_ovality", "limit", 0.3239, 0.0159, 0.05, "f_0 = 5 %, the tool maximum"),
    ("thin_elastic", "nonlinear", 0.6, 0.01, 0.01, "D/t = 60, p_el < p_p"),
    ("thick_plastic", "nonlinear", 0.2, 0.02, 0.01, "D/t = 10, p_p << p_el"),
    (
        "tiny_ovality",
        "unusual",
        0.3239,
        0.0159,
        1e-9,
        "f_0 = 1e-9, a mathematical limit below the stated minimum 0.005, must tend to the "
        "round result",
    ),
):
    o = oval(d, t, 450, f0)
    case(
        "ovality_collapse",
        name,
        kind,
        oval_args(d, t, 450, f0),
        o,
        f"{note}: p_el = {o['elastic_collapse_pressure_mpa']:.5f}, p_p = "
        f"{o['plastic_collapse_pressure_mpa']:.5f}; cubic root by the trigonometric method = "
        f"{o['collapse_pressure_mpa']:.6f} MPa",
        "dnv-f101-collapse",
        tol=1e-8,
        gap=OVALITY_ISSUE,
    )


# ---------------------------------------------------------------------------
# ASME B31 wall thickness
# ---------------------------------------------------------------------------


def wt_args(p, d, ca, mill, **blocks):
    return (
        dict(
            design_pressure_mpa=p,
            outside_diameter_mm=d,
            corrosion_allowance_mm=ca,
            mill_undertolerance_fraction=mill,
        )
        | blocks
    )


t314 = 10 * 323.9 / (2 * 0.72 * 1 * 448) + 1.5
case(
    "pipe_wall_thickness",
    "b31_4",
    "typical",
    wt_args(
        10,
        323.9,
        1.5,
        0.125,
        smys_mpa=448,
        b31_4=dict(design_factor=0.72, joint_factor=1),
    ),
    dict(governing_code="ASME B31.4", governing_nominal_thickness_mm=t314),
    f"t = P D / (2 F E S) = 10 x 323.9 / (2 x 0.72 x 448) + 1.5 = {t314:.6f} mm (no mill)",
    "asme-b31",
)
t318 = 7 * 610 / (2 * 448 * 0.5 * 1 * 0.967) + 1
case(
    "pipe_wall_thickness",
    "b31_8_class3_hot",
    "typical",
    wt_args(
        7,
        610,
        1,
        0.125,
        smys_mpa=448,
        b31_8=dict(
            design_factor=0.5, joint_factor=1, temperature_derating_factor=0.967
        ),
    ),
    dict(governing_nominal_thickness_mm=t318),
    f"t = P D / (2 S F E T) = 7 x 610 / (2 x 448 x 0.5 x 0.967) + 1 = {t318:.6f} mm "
    "(T = 0.967 at 300 F, 49 CFR 192.115; leaving T out would give 10.53125 mm)",
    "cfr-192-105",
)
t3 = 5 * 168.3 / (2 * (137.9 * 1 * 1 + 5 * 0.4))
t3n = (t3 + 1.5) / (1 - 0.125)
case(
    "pipe_wall_thickness",
    "b31_3",
    "typical",
    wt_args(
        5,
        168.3,
        1.5,
        0.125,
        smts_mpa=415,
        b31_3=dict(
            allowable_stress_mpa=137.9, quality_factor=1, weld_strength_factor=1, y=0.4
        ),
    ),
    dict(governing_nominal_thickness_mm=t3n),
    f"t = P D / (2 (S E W + P Y)) = {t3:.6f}; (t + 1.5) / 0.875 = {t3n:.6f} mm",
    "asme-b31",
)
t1 = 5 * 168.3 / (2 * (118 * 0.85 * 1 + 5 * 0.4)) + 1.5
t1n = t1 / (1 - 0.125)
case(
    "pipe_wall_thickness",
    "b31_1_welded",
    "typical",
    wt_args(
        5,
        168.3,
        1.5,
        0.125,
        smts_mpa=415,
        b31_1=dict(
            allowable_stress_mpa=118,
            joint_efficiency=0.85,
            weld_strength_factor=1,
            y=0.4,
        ),
    ),
    dict(governing_nominal_thickness_mm=t1n),
    f"t_m = P D / (2 (S E W + P y)) + A = {t1:.6f}; / 0.875 = {t1n:.6f} mm",
    "asme-b31",
)
all4 = dict(
    b31_1=dict(
        allowable_stress_mpa=118, joint_efficiency=1, weld_strength_factor=1, y=0.4
    ),
    b31_3=dict(
        allowable_stress_mpa=137.9, quality_factor=1, weld_strength_factor=1, y=0.4
    ),
    b31_4=dict(design_factor=0.72, joint_factor=1),
    b31_8=dict(design_factor=0.4, joint_factor=1, temperature_derating_factor=1),
)
w = {
    "ASME B31.1": (8 * 273.1 / (2 * (118 + 8 * 0.4)) + 2) / 0.875,
    "ASME B31.3": (8 * 273.1 / (2 * (137.9 + 8 * 0.4)) + 2) / 0.875,
    "ASME B31.4": 8 * 273.1 / (2 * 0.72 * 448) + 2,
    "ASME B31.8": 8 * 273.1 / (2 * 448 * 0.4) + 2,
}
gov = max(w, key=w.get)
case(
    "pipe_wall_thickness",
    "all_four",
    "nonlinear",
    wt_args(8, 273.1, 2, 0.125, smys_mpa=448, smts_mpa=415 * 1.25, **all4),
    dict(
        governing_code=gov,
        governing_nominal_thickness_mm=w[gov],
        thinnest_nominal_thickness_mm=min(w.values()),
    ),
    "Each code by its own equation; governing = largest nominal: "
    + ", ".join(f"{k} {v:.4f}" for k, v in w.items()),
    "asme-b31",
)
case(
    "pipe_wall_thickness",
    "b31_4_f_max",
    "limit",
    wt_args(
        15, 508, 0, 0, smys_mpa=483, b31_4=dict(design_factor=0.72, joint_factor=1)
    ),
    dict(governing_nominal_thickness_mm=15 * 508 / (2 * 0.72 * 483)),
    f"F = 0.72, the stated maximum; t = {15 * 508 / (2 * 0.72 * 483):.6f} mm",
    "asme-b31",
)
case(
    "pipe_wall_thickness",
    "small_bore_integers",
    "unusual",
    wt_args(10, 60, 0, 0, smys_mpa=240, b31_4=dict(design_factor=0.72, joint_factor=1)),
    dict(governing_nominal_thickness_mm=10 * 60 / (2 * 0.72 * 240)),
    f"Integer JSON inputs; 10 x 60 / (2 x 0.72 x 240) = {10 * 60 / (2 * 0.72 * 240):.6f} mm",
    "asme-b31",
)


# ---------------------------------------------------------------------------
# Weight, strain, growth, pressure
# ---------------------------------------------------------------------------


def sub_weight(d, t, rs, rc, tc, ri, rw):
    di, dc = d - 2 * t, d + 2 * tc
    steel = rs * pi / 4 * (d**2 - di**2)
    coat = rc * pi / 4 * (dc**2 - d**2)
    cont = ri * pi / 4 * di**2
    disp = rw * pi / 4 * dc**2
    return dict(
        submerged_weight_n_per_m=(steel + coat + cont - disp) * 9.81,
        coated_diameter_m=dc,
        steel_mass_kg_per_m=steel,
        displaced_water_mass_kg_per_m=disp,
    )


def sw_args(d, t, rs, rc, tc, ri, rw):
    return dict(
        outside_diameter_m=d,
        wall_thickness_m=t,
        steel_density_kg_m3=rs,
        coating_density_kg_m3=rc,
        coating_thickness_m=tc,
        contents_density_kg_m3=ri,
        water_density_kg_m3=rw,
    )


for name, kind, vals, note in (
    ("bare_empty", "typical", (0.3239, 0.0159, 7850, 0, 0, 0, 1025), "bare, empty"),
    (
        "concrete_flooded",
        "typical",
        (0.5080, 0.0191, 7850, 3040, 0.06, 1025, 1025),
        "60 mm concrete at 3040 kg/m3, flooded",
    ),
    (
        "buoyant",
        "nonlinear",
        (0.6096, 0.0127, 7850, 950, 0.005, 0, 1025),
        "thin-wall large bore, empty: net upward (negative)",
    ),
    (
        "gas_filled",
        "typical",
        (0.3239, 0.0159, 7850, 940, 0.003, 120, 1025),
        "3 mm polyethylene, gas at 120 kg/m3",
    ),
    (
        "fresh_water",
        "unusual",
        (0.1683, 0.0071, 7850, 0, 0, 1000, 1000),
        "fresh water inside and outside",
    ),
    (
        "integers",
        "unusual",
        (1, 0.025, 7850, 0, 0, 0, 1025),
        "JSON integer diameter and densities",
    ),
    (
        "tool_minima",
        "limit",
        (0.01, 0.001, 7850, 2000, 0.0, 1000, 1025),
        "D and t at the stated minima; coating density given with zero thickness adds no mass",
    ),
):
    sw = sub_weight(*vals)
    case(
        "submerged_pipe_weight",
        name,
        kind,
        sw_args(*vals),
        sw,
        f"{note}: (steel + coating + contents - displaced) x 9.81 = "
        f"{sw['submerged_weight_n_per_m']:.6f} N/m",
        "archimedes",
    )


def slay_check(d, t, s, r_sag, r_over, h_sag, h_over, ov, fo, saf, f1):
    *_, pc = collapse_parts(d, t, s)
    if d / t > 50:
        raise ValueError("D/t exceeds the Equation (13) limit of 50")
    eb = t / (2 * d)
    _nonnegative(sagbend_depth=h_sag, overbend_depth=h_over, ovality=ov)
    _positive(
        sagbend_radius=r_sag,
        overbend_radius=r_over,
        collapse_factor=fo,
        amplification=saf,
        bending_factor=f1,
    )
    g = 1 / (1 + 20 * ov / 100)
    out = {}
    for region, r, h in (("sagbend", r_sag, h_sag), ("overbend", r_over, h_over)):
        if d / r > 0.1:
            raise ValueError("bend radius must be finite and at least ten diameters")
        eps = d / (2 * r)
        ratio = RHO_G * h / 1e6 / (fo * pc)
        out[f"{region}_strain"] = eps
        out[f"{region}_allowable_strain"] = max(0.0, eb * (g - ratio) / f1)
        out[f"{region}_utilisation"] = (f1 * saf * eps / eb + ratio) / g
    out["pass_fail"] = grade(
        max(out["sagbend_utilisation"], out["overbend_utilisation"])
    )
    return out


def slay_args(d, r_sag, r_over, **check):
    return (
        dict(outside_diameter_m=d, sagbend_radius_m=r_sag, overbend_radius_m=r_over)
        | check
    )


def full(t, s, h_sag, h_over, ov, man, saf, f1):
    return dict(
        wall_thickness_m=t,
        smys_mpa=s,
        sagbend_water_depth_m=h_sag,
        overbend_water_depth_m=h_over,
        ovality_percent=ov,
        manufacturing=man,
        strain_amplification_factor=saf,
        bending_safety_factor=f1,
    )


case(
    "slay_strain",
    "geometry_only",
    "typical",
    slay_args(0.3239, 150, 110),
    dict(sagbend_strain=0.3239 / 300, overbend_strain=0.3239 / 220, pass_fail=ABSENT),
    "eps = D / 2R; no verdict without the check inputs",
    "bend-strain",
)
s1 = slay_check(0.3239, 0.0159, 450, 150, 110, 200, 0, 0.5, 0.7, 1.0, 2.0)
case(
    "slay_strain",
    "checked",
    "typical",
    slay_args(0.3239, 150, 110, **full(0.0159, 450, 200, 0, 0.5, "seamless", 1.0, 2.0)),
    s1,
    f"sagbend at 200 m: allowable = eps_b (g - p/(f_o P_c)) / f_1 = "
    f"{s1['sagbend_allowable_strain']:.8f}",
    "api1111-bending",
)
s2 = slay_check(0.3239, 0.0159, 450, 3.239, 3.239, 0, 0, 0.5, 0.7, 1.0, 2.0)
case(
    "slay_strain",
    "radius_10d",
    "limit",
    slay_args(
        0.3239, 3.239, 3.239, **full(0.0159, 450, 0, 0, 0.5, "seamless", 1.0, 2.0)
    ),
    dict(sagbend_strain=0.05, overbend_strain=0.05, pass_fail=s2["pass_fail"]),
    "R = 10 D is the stated minimum: strain 5 %, accepted, and fails the check",
    "bend-strain",
)
s3 = slay_check(0.3239, 0.0159, 450, 150, 110, 200, 0, 0.5, 0.7, 1.2, 2.0)
case(
    "slay_strain",
    "amplified",
    "nonlinear",
    slay_args(0.3239, 150, 110, **full(0.0159, 450, 200, 0, 0.5, "seamless", 1.2, 2.0)),
    dict(
        overbend_utilisation=s3["overbend_utilisation"],
        sagbend_utilisation=s3["sagbend_utilisation"],
        pass_fail=s3["pass_fail"],
    ),
    f"SAF 1.2 multiplies the strain term: overbend {s3['overbend_utilisation']:.6f}",
    "api1111-bending",
)
s4 = slay_check(0.5, 0.01, 450, 400, 300, 1500, 0, 1.0, 0.6, 1.0, 2.0)
case(
    "slay_strain",
    "pressure_uses_all",
    "nonlinear",
    slay_args(0.5, 400, 300, **full(0.01, 450, 1500, 0, 1.0, "dsaw", 1.0, 2.0)),
    dict(
        sagbend_allowable_strain=0.0,
        pass_fail="FAIL",
        sagbend_utilisation=s4["sagbend_utilisation"],
    ),
    f"D/t 50, DSAW, 1500 m: p/(f_o P_c) = {RHO_G * 1500 / 1e6 / (0.6 * collapse_parts(0.5, 0.01, 450)[2]):.4f}"
    " > g, so no strain is allowed",
    "api1111-bending",
)
case(
    "slay_strain",
    "partial_check",
    "unusual",
    slay_args(0.3239, 150, 110, wall_thickness_m=0.0159, smys_mpa=450),
    REFUSED,
    "Two of the eight check inputs: the tool states no defaults, so refuse",
    "api1111-bending",
)
case(
    "slay_strain",
    "radius_below_10d",
    "unusual",
    slay_args(0.3239, 3.2, 110),
    REFUSED,
    "R = 3.2 m < 10 D = 3.239 m, below the stated minimum",
    "bend-strain",
    interface_only=True,
)


def growth(length, alpha, dt):
    return dict(
        free_growth_m=length * alpha * dt,
        free_growth_mm=length * alpha * dt * 1000,
        thermal_strain=alpha * dt,
    )


def tg_args(length, alpha, dt):
    return dict(
        length_m=length, expansion_coefficient_per_c=alpha, temperature_change_c=dt
    )


case(
    "thermal_growth",
    "openstax_bridge",
    "typical",
    tg_args(1275, 12e-6, 55),
    dict(free_growth_m=0.84),
    "OpenStax Example 1.2 (Golden Gate bridge): 1275 m steel span, alpha 12e-6 /C, "
    "-15 to 40 C: 1275 x 0.000012 x 55 = 0.8415 m, printed as 0.84 m (two figures)",
    "openstax-thermal",
    tol=0.002,
)
case(
    "thermal_growth",
    "pipeline_spool",
    "typical",
    tg_args(1000, 11.7e-6, 60),
    growth(1000, 11.7e-6, 60),
    "1000 x 11.7e-6 x 60 = 0.702 m",
    "openstax-thermal",
)
case(
    "thermal_growth",
    "cooling",
    "unusual",
    tg_args(500, 17e-6, -120),
    growth(500, 17e-6, -120),
    "Negative change shortens: 500 x 17e-6 x -120 = -1.02 m",
    "openstax-thermal",
)
case(
    "thermal_growth",
    "zero_length",
    "limit",
    tg_args(0, 11.7e-6, 60),
    dict(free_growth_m=0.0, thermal_strain=11.7e-6 * 60),
    "L = 0 gives zero growth",
    "openstax-thermal",
)
case(
    "thermal_growth",
    "upper_limits",
    "limit",
    tg_args(100000, 1e-4, 500),
    growth(100000, 1e-4, 500),
    "All inputs at the stated maxima: 5000 m",
    "openstax-thermal",
)
case(
    "thermal_growth",
    "integers_zero_alpha",
    "unusual",
    tg_args(250, 0, 80),
    dict(free_growth_m=0.0, free_growth_mm=0.0, thermal_strain=0.0),
    "Integer inputs, alpha 0",
    "openstax-thermal",
)


def head(rho, h, g, ps):
    p = ps + rho * g * h
    psi = p / (0.45359237 * 9.80665 / 0.0254**2)
    return dict(
        seabed_pressure_pa=p,
        seabed_pressure_mpa=p / 1e6,
        seabed_pressure_bar=p / 1e5,
        seabed_pressure_psi=psi,
        column_pressure_rise_pa=rho * g * h,
    )


def sp_args(rho, h, g, ps):
    return dict(density_kg_m3=rho, height_m=h, gravity_m_s2=g, surface_pressure_pa=ps)


case(
    "seabed_pressure",
    "openstax_dam",
    "typical",
    sp_args(1000, 40, 9.80, 0),
    dict(seabed_pressure_pa=3.92e5),
    "OpenStax University Physics 1, Example 14.1: average pressure on an 80 m "
    "dam face is at h/2 = 40 m: 40 x 1000 x 9.80 = 3.92e5 N/m2",
    "openstax-pressure",
    tol=1e-3,
)
case(
    "seabed_pressure",
    "seawater_1000m_abs",
    "typical",
    sp_args(1025, 1000, 9.80665, 101325),
    head(1025, 1000, 9.80665, 101325),
    "101325 + 1025 x 9.80665 x 1000",
    "openstax-pressure",
)
case(
    "seabed_pressure",
    "zero_height",
    "limit",
    sp_args(1025, 0, 9.81, 101325),
    head(1025, 0, 9.81, 101325),
    "h = 0 returns the surface pressure",
    "openstax-pressure",
)
case(
    "seabed_pressure",
    "trench_12000m",
    "limit",
    sp_args(1050, 12000, 9.83, 0),
    head(1050, 12000, 9.83, 0),
    "Stated maximum height",
    "openstax-pressure",
)
case(
    "seabed_pressure",
    "one_psi",
    "unusual",
    sp_args(1000, 0, 9.81, 6894.757293168361),
    dict(seabed_pressure_psi=1.0),
    "Surface pressure of exactly 1 psi (lb x g_n / in^2) and no column must read 1 psi",
    "psi",
    tol=1e-12,
)
case(
    "seabed_pressure",
    "mud_column",
    "typical",
    sp_args(1800, 3000, 9.81, 0),
    head(1800, 3000, 9.81, 0),
    "1800 x 9.81 x 3000 = 52.974 MPa",
    "openstax-pressure",
)


def morison(d, u, a, rho, cd, cm, cl):
    drag = 0.5 * rho * cd * d * u * abs(u)
    inertia = rho * cm * pi * d**2 / 4 * a
    return dict(
        drag_n_per_m=drag,
        inertia_n_per_m=inertia,
        total_horizontal_n_per_m=drag + inertia,
        lift_n_per_m=0.5 * rho * cl * d * u**2,
    )


def mo_args(d, u, a, rho, cd, cm, cl):
    return dict(
        coated_diameter_m=d,
        water_velocity_m_s=u,
        water_acceleration_m_s2=a,
        water_density_kg_m3=rho,
        cd=cd,
        cm=cm,
        cl=cl,
    )


for name, kind, vals, note in (
    ("typical", "typical", (0.42, 1.2, 0.5, 1025, 0.9, 3.29, 0.9), "wave plus current"),
    (
        "reversed",
        "nonlinear",
        (0.42, -1.2, -0.5, 1025, 0.9, 3.29, 0.9),
        "flow reversal: drag keeps the sign of U, lift does not",
    ),
    (
        "inertia_only",
        "limit",
        (0.42, 0, 0.8, 1025, 0.9, 3.29, 0.9),
        "U = 0 at a velocity zero crossing, where |a| peaks (in linear wave theory the "
        "peak horizontal velocity is at the crest)",
    ),
    (
        "drag_only",
        "limit",
        (0.42, 1.5, 0, 1025, 1.2, 2.0, 0.9),
        "a = 0 at the peak velocity",
    ),
    (
        "opposed",
        "nonlinear",
        (0.42, 0.8, -1.0, 1025, 0.9, 3.29, 0.9),
        "drag and inertia of opposite sign",
    ),
    (
        "max_velocity",
        "limit",
        (0.3, 20, 0, 1025, 0.7, 2.0, 0.5),
        "U = 20 m/s, the stated maximum",
    ),
):
    m = morison(*vals)
    case(
        "morison_pipe_loads",
        name,
        kind,
        mo_args(*vals),
        m,
        f"{note}: drag 0.5 rho Cd D U|U| = {m['drag_n_per_m']:.6f}, inertia rho Cm pi D^2/4 a = "
        f"{m['inertia_n_per_m']:.6f}, lift 0.5 rho Cl D U^2 = {m['lift_n_per_m']:.6f} N/m",
        "morison",
    )


# ---------------------------------------------------------------------------
# J-tube pull-in
# ---------------------------------------------------------------------------


def arc_tension(t0, w, mu, radius, phi0, phi1, steps=20000):
    """RK4 integration of dT/ds = w sin(phi) + mu |eps T / R - w cos(phi)| along the arc.

    Independent of the closed form used by the tool: s is the arc length, phi = phi0 + eps s/R.
    """
    if type(steps) is not int or steps <= 0:
        raise ValueError("steps must be a positive integer")
    _positive(radius=radius)
    _nonnegative(tension=t0, friction=mu)
    _finite(weight=w, start=phi0, end=phi1)
    eps = 1 if phi1 > phi0 else -1
    length = radius * abs(phi1 - phi0)
    h = length / steps

    def f(s, tension):
        phi = phi0 + eps * s / radius
        return w * sin(phi) + mu * abs(eps * tension / radius - w * cos(phi))

    tension, s = t0, 0.0
    for _ in range(steps):
        k1 = f(s, tension)
        k2 = f(s + h / 2, tension + h * k1 / 2)
        k3 = f(s + h / 2, tension + h * k2 / 2)
        k4 = f(s + h, tension + h * k3)
        tension += h * (k1 + 2 * k2 + 2 * k3 + k4) / 6
        s += h
    return tension


def jt_args(path, line, mu, t0, clearance, **extra):
    return (
        dict(
            path=path,
            line=line,
            friction_coefficient=mu,
            friction_basis="case input",
            back_tension_kn=t0,
            back_tension_basis="case input",
            radial_clearance_m=clearance,
            radial_clearance_basis="case input",
        )
        | extra
    )


def straight(length, angle):
    return dict(kind="straight", length_m=length, inclination_deg=angle)


def bend(radius, a0, a1):
    return dict(
        kind="bend", radius_m=radius, start_inclination_deg=a0, end_inclination_deg=a1
    )


def wire(length, w, **product):
    return [dict(name="line", length_m=length, submerged_weight_kn_m=w) | product]


case(
    "jtube_pull_in",
    "vertical_lift",
    "typical",
    jt_args([straight(150, 90)], wire(150, 0.8), 0.3, 20, 0.1),
    dict(top_tension_kn=20 + 0.8 * 150, rise_m=150.0),
    "Vertical: no normal force, T = T0 + w L = 20 + 120 kN",
    "capstan",
)
ti = 10 + 0.5 * 80 * (sin(radians(30)) + 0.25 * cos(radians(30)))
case(
    "jtube_pull_in",
    "incline_30",
    "typical",
    jt_args([straight(80, 30)], wire(80, 0.5), 0.25, 10, 0.1),
    dict(top_tension_kn=ti, rise_m=40.0),
    f"Rough incline: T = T0 + w L (sin 30 + mu cos 30) = {ti:.6f} kN",
    "capstan",
)
tc = 50 * exp(0.2 * pi / 2)
case(
    "jtube_pull_in",
    "capstan_quarter",
    "nonlinear",
    jt_args([bend(10, 0, 90)], wire(10 * pi / 2 + 1, 0), 0.2, 50, 0.05),
    dict(top_tension_kn=tc),
    f"Weightless line, 90 deg: T = 50 exp(0.2 pi/2) = {tc:.6f} kN",
    "capstan",
    tol=1e-9,
)
tj = arc_tension(30 + 0.3 * 1.2 * 20, 1.2, 0.3, 15, 0.0, pi / 2) + 1.2 * 60
case(
    "jtube_pull_in",
    "j_shape_weighted",
    "nonlinear",
    jt_args(
        [straight(20, 0), bend(15, 0, 90), straight(60, 90)],
        wire(20 + 15 * pi / 2 + 60, 1.2),
        0.3,
        30,
        0.1,
    ),
    dict(top_tension_kn=tj, rise_m=75.0),
    f"Seabed run 30 + 0.3 x 1.2 x 20, weighted bend by RK4 (20000 steps), riser + 1.2 x 60 = "
    f"{tj:.6f} kN",
    "string-ode",
    tol=1e-7,
)
case(
    "jtube_pull_in",
    "no_friction_no_back",
    "limit",
    jt_args(
        [straight(20, 0), bend(15, 0, 90), straight(60, 90)],
        wire(20 + 15 * pi / 2 + 60, 1.2),
        0,
        0,
        0.1,
    ),
    dict(top_tension_kn=1.2 * 75),
    "mu = 0 and T0 = 0: T = w x rise = 1.2 x 75 = 90 kN",
    "capstan",
)
# Product in the bend with EI = E I and E = 20 GPa (a composite-like product), so the
# bending stress is E D / (2 R') exactly, independent of I.
od, idi = 0.2731, 0.2413
inertia_m4 = pi * (od**4 - idi**4) / 64
sigma = 20000 * od / (2 * (15 - 0.1))
case(
    "jtube_pull_in",
    "product_bending",
    "typical",
    jt_args(
        [straight(20, 0), bend(15, 0, 90), straight(60, 90)],
        wire(
            20 + 15 * pi / 2 + 60,
            1.2,
            outer_diameter_m=od,
            inner_diameter_m=idi,
            bending_stiffness_kn_m2=20e6 * inertia_m4,
        ),
        0.3,
        30,
        0.1,
        allowable_bending_stress_mpa=300,
        allowable_basis="case input",
    ),
    dict(
        peak_bending_stress_mpa=sigma,
        bending_pass_fail="PASS",
        bending_utilisation=sigma / 300,
    ),
    f"Pulled tight on the intrados: R' = R - c = 14.9 m; sigma = E D / 2R' = 20000 x 0.2731 / "
    f"29.8 = {sigma:.6f} MPa",
    "bend-strain",
)
case(
    "jtube_pull_in",
    "short_line",
    "unusual",
    jt_args([straight(150, 90)], wire(100, 0.8), 0.3, 20, 0.1),
    REFUSED,
    "Line shorter than the path cannot be pulled through",
    "capstan",
)
case(
    "jtube_pull_in",
    "kinked_path",
    "unusual",
    jt_args([straight(20, 0), straight(60, 90)], wire(80, 1.0), 0.3, 20, 0.1),
    REFUSED,
    "A 90 deg corner without a bend: a string cannot carry a point bend",
    "capstan",
)


def by_tool():
    out: dict[str, list[dict]] = {}
    for c in CASES:
        out.setdefault(c["tool"], []).append(c)
    return out


TOOLS = sorted(by_tool())
