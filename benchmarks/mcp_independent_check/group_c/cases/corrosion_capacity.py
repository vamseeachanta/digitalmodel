"""corrosion_capacity: independent cases. DNV-RP-F101 (October 2010) Part B Sec. 8.2 step 1, single defect under internal pressure."""

import math

TOOL = "corrosion_capacity"
FUNCTION = "digitalmodel.asset_integrity.dnv_rp_f101.dnv_f101_single_defect"
UNITS_AND_DEFAULTS = [
    "outside_diameter_in, wall_thickness_in, defect_depth_in, defect_length_in: tool in, function D, t, d, L in - agree",
    "smts_psi: tool psi, function smts_psi psi - agree; the tool refuses above 90,650 psi (X80, 2010 Sec. 1.8), the function "
    "computes and flags the result outside its applicability",
    "pipe_temperature_c: tool degC, required; function temperature_c degC, optional (not checked when omitted) - agree in unit; "
    "the tool always checks it",
    "smts_reduction_psi: tool psi, required above 50 degC, no default; function smts_derating_psi psi, required above 50 degC, "
    "no default - agree (both refuse a zero reduction above 50 degC and a reduction >= SMTS)",
    "d/t: the tool refuses d/t > 0.85; the function evaluates it and flags it outside Sec. 1.8 - the tool is stricter",
    "result: tool capacity_pressure_psi is the unfactored failure pressure Pf; the function also returns an allowable pressure "
    "with F1 0.9 x F2 0.72 by default, which the tool does not report - agree on Pf",
    "tensile_strength_used_psi (tool) is details['f_u_psi'] of the function - agree",
    "geometry: the tool requires D > 2t; the function requires only D > t, so it evaluates a wall of half the diameter or more "
    "- a finding (unusual_diameter_equal_twice_wall_refused, unusual_wall_above_half_diameter_refused)",
]
DIRECT_FIELDS = {"capacity_pressure_psi", "intact_pressure_psi", "d_over_t", "Q", "tensile_strength_used_psi"}

PSI_PER_MPA = 1 / 0.006894757293168361  # 1 psi = 6894.757293168361 Pa
MM = 1 / 25.4  # in per mm


def f101(D, t, d, L, smts, reduction=0.0):
    """Part B 8.2 step 1: Q = sqrt(1 + 0.31 (L / sqrt(D t))^2), Pf = 2 t fu / (D - t) (1 - d/t) / (1 - d / (t Q))."""
    fu = smts - reduction
    q = math.sqrt(1 + 0.31 * (L / math.sqrt(D * t)) ** 2)
    intact = 2 * t * fu / (D - t)
    return {
        "capacity_pressure_psi": intact * (1 - d / t) / (1 - d / (t * q)),
        "intact_pressure_psi": intact,
        "d_over_t": d / t,
        "Q": q,
        "tensile_strength_used_psi": fu,
    }


def args(D, t, d, L, smts, temp=20, reduction=None):
    a = dict(outside_diameter_in=D, wall_thickness_in=t, defect_depth_in=d, defect_length_in=L, smts_psi=smts,
             pipe_temperature_c=temp)
    if reduction is not None:
        a["smts_reduction_psi"] = reduction
    return a


def metric(D, t, d, L, smts_mpa):
    return args(D * MM, t * MM, d * MM, L * MM, smts_mpa * PSI_PER_MPA)


UNITS = {
    "capacity_pressure_psi": "psi",
    "intact_pressure_psi": "psi",
    "d_over_t": "-",
    "Q": "-",
    "tensile_strength_used_psi": "psi",
}
F101 = "DNV-RP-F101 (October 2010)"
METHOD = (
    f"closed form: {F101} Part B Sec. 8.2 step 1, Q = sqrt(1 + 0.31 (L / sqrt(D t))^2), "
    "Pf = 2 t fu / (D - t) x (1 - d/t) / (1 - d / (t Q)); the same equation in the pipenostics R package dnvpf() (CRAN), "
    "whose printed examples reproduce DNV-RP-F101 Examples 6 and 7"
)
PIPENOSTICS = "pipenostics dnvpf() documentation (CRAN), example output 15.86626 and 34.01183 MPa"
# 0.5 of the last published digit (0.01 N/mm2), in psi.
PUBLISHED_TOL = {"abs": 0.005 * PSI_PER_MPA}


def published(case_id, kind, D, t, d, L, smts_mpa, pf_mpa, source, note, status="confirmed"):
    a = metric(D, t, d, L, smts_mpa)
    got = f101(a["outside_diameter_in"], a["wall_thickness_in"], a["defect_depth_in"], a["defect_length_in"], a["smts_psi"])
    return dict(
        id=case_id,
        kind=kind,
        args=a,
        expected={"capacity_pressure_psi": pf_mpa * PSI_PER_MPA},
        tol=PUBLISHED_TOL,
        units={"capacity_pressure_psi": "psi"},
        source=source,
        status=status,
        note=f"{note} In inches and psi (25.4 mm/in, 6894.757 Pa/psi): Pf {pf_mpa} N/mm2 = {pf_mpa * PSI_PER_MPA:.2f} psi; "
        f"the closed form gives Q {got['Q']:.4f}, Pf {got['capacity_pressure_psi'] / PSI_PER_MPA:.4f} N/mm2. "
        "Tolerance 0.005 N/mm2 (0.725 psi) is the published rounding.",
    )


def closed(case_id, kind, a, note, status="confirmed", source=METHOD, **extra):
    expected = f101(a["outside_diameter_in"], a["wall_thickness_in"], a["defect_depth_in"], a["defect_length_in"],
                    a["smts_psi"], a.get("smts_reduction_psi", 0.0))
    return dict(id=case_id, kind=kind, args=a, expected=expected, tol={"rel": 1e-9}, units=UNITS, source=source,
                status=status, note=note, **extra)


PARENT = "same inputs as benchmarks/mcp_independent_check corrections.py corrosion_capacity"
HOT = args(20, 0.5, 0.25, 10, 70000, 50)
LIMIT = args(22, 0.5, 0.425, 7.3, 70400)
LONG = args(20, 0.5, 0.25, 1000, 70000)
INTS = args(40, 2, 1, 10, 70000)

CASES = [
    published(
        "published_dnv_example_6", "typical", 812.8, 19.10, 13.4, 203.2, 530.9, 15.87,
        f"published: {F101} Appendix B, Example 6, step 1 Pf = 15.87 N/mm2 (X65); {PIPENOSTICS}",
        "D 812.8 mm, t 19.10 mm, SMTS 530.9 N/mm2, L 203.2 mm, d 13.4 mm (d/t 0.7016). sqrt(Dt) = 124.597 mm, "
        "Q = sqrt(1 + 0.31 x 1.63086^2) = 1.3507, 2 t fu / (D - t) = 25.552 N/mm2, x 0.29843 / 0.48060 = 15.866 N/mm2.",
    ),
    published(
        "published_dnv_example_7_pressure_only", "typical", 219.0, 14.5, 9.0, 200.0, 455.1, 34.01,
        f"published: {F101} Appendix B, Example 7, step 3 Ppress = 34.01 N/mm2, Q = 2.2147 (X52); {PIPENOSTICS} (d 9.0 mm)",
        "D 219.0 mm, t 14.5 mm, L 200 mm, SMTS 455.1 N/mm2; DNV states d as 62 % of t, and 34.01 is reproduced with d = 9.0 mm "
        "(d/t 0.6207, as in the pipenostics example); exactly 0.62 t = 8.99 mm would give 34.06. Q = sqrt(1 + 0.31 x 3.54912^2) "
        "= 2.2147, 2 t fu / (D - t) = 64.537 N/mm2, x 0.37931 / 0.71974 = 34.012 N/mm2. Only step 3 (internal pressure alone) "
        "is checked, not the compressive-stress step 4.",
    ),
    published(
        "published_dnv_example_10_average_depth", "typical", 762.0, 22.1, 13.26, 572.0, 525.3, 16.23,
        f"published: {F101} Appendix B, Example 10, step 2 (single defect at average depth) Pf = 16.23 N/mm2; "
        f"equation as in {PIPENOSTICS}",
        "D 762.0 mm, t 22.1 mm, SMTS 525.3 N/mm2, total length 572.0 mm, average depth 13.26 mm (d/t 0.6000). "
        "Q = sqrt(1 + 0.31 x 4.40780^2) = 2.6501, 2 t fu / (D - t) = 31.380 N/mm2, x 0.4 / 0.77359 = 16.226 N/mm2.",
    ),
    published(
        "nonlinear_dnv_example_10_maximum_depth", "nonlinear", 762.0, 22.1, 17.1, 572.0, 525.3, 10.03,
        f"published: {F101} Appendix B, Example 10, step 15 (total length, maximum depth) Pf = 10.03 N/mm2; "
        f"equation as in {PIPENOSTICS}",
        "Same pipe with the maximum depth 17.1 mm (d/t 0.7738, near the 0.85 limit): the depth term (1 - d/t) / (1 - d/(tQ)) "
        "falls from 0.5171 at d/t 0.6 to 0.3195, Pf = 31.380 x 0.3195 = 10.027 N/mm2.",
    ),
    published(
        "published_dnv_example_11_maximum_depth", "typical", 611.0, 8.20, 2.8, 289.0, 571.0, 11.86,
        f"published: {F101} Appendix B, Example 11, step 15 Pf = 11.86 N/mm2; equation as in {PIPENOSTICS}",
        "D 611.0 mm, t 8.20 mm, SMTS 571.0 N/mm2, L 289.0 mm, d 2.8 mm (d/t 0.3415). Q = sqrt(1 + 0.31 x 4.08291^2) = 2.4835, "
        "2 t fu / (D - t) = 15.535 N/mm2, x 0.65854 / 0.86251 = 11.861 N/mm2.",
    ),
    closed(
        "limit_50c_no_reduction_parent", "limit", HOT,
        f"{PARENT} at_50. 50 degC is the last temperature without a reduction (2.6): fu = 70,000 psi. sqrt(20 x 0.5) = 3.16228, "
        "Q = sqrt(1 + 0.31 x 10) = 2.024846, intact 2 x 0.5 x 70000 / 19.5 = 3589.744 psi, x 0.5 / (1 - 0.5 / 2.024846) = "
        "0.663954, Pf = 2383.414 psi.",
        source=METHOD + f"; temperature limit {F101} Sec. 2.6",
    ),
    closed(
        "typical_100c_supplied_reduction_parent", "typical", args(20, 0.5, 0.25, 10, 70000, 100, 4000),
        f"{PARENT} reduced. 100 degC with a supplied 4,000 psi reduction (synthetic input, no material curve implied): "
        "fu = 66,000 psi, intact 3384.615 psi, Pf = 3384.615 x 0.663954 = 2247.219 psi; Q 2.024846 unchanged.",
        status="assumed",
        source=METHOD + f"; fu = SMTS - reduction above 50 degC, {F101} Sec. 2.6 and Fig. 2-3 (one source only)",
    ),
    dict(
        id="unusual_100c_missing_reduction_refused",
        direct_expected={"raises": "ValueError", "match": "smts_derating_psi is required above 50 degC"},
        kind="unusual",
        args=args(20, 0.5, 0.25, 10, 70000, 100),
        expected={"refused": True},
        refusal_match="smts_reduction_psi above 0 is required for a pipe_temperature_c above 50 degC",
        units={},
        source=f"{F101} Sec. 2.6: tensile strength reduced above 50 degC; the reduction is material data, no default",
        status="confirmed",
        note=f"{PARENT} missing_reduction. 100 degC without smts_reduction_psi: the tool and the function must refuse.",
    ),
    dict(
        id="unusual_above_50c_zero_reduction_refused",
        direct_expected={"raises": "ValueError", "match": "smts_derating_psi must be above 0"},
        kind="unusual",
        args=args(20, 0.5, 0.25, 10, 70000, 50.5, 0),
        expected={"refused": True},
        refusal_match="smts_reduction_psi above 0 is required for a pipe_temperature_c above 50 degC",
        units={},
        source=f"{F101} Sec. 2.6: a reduction applies above 50 degC",
        status="confirmed",
        note="50.5 degC with a zero reduction is a missing reduction in disguise: both channels must refuse.",
    ),
    closed(
        "limit_depth_ratio_085", "limit", LIMIT,
        "d/t = 0.425 / 0.5 = 0.85, the limit of Sec. 1.8, accepted at equality. sqrt(22 x 0.5) = 3.316625, "
        "Q = sqrt(1 + 0.31 x 4.844545) = 1.581711, intact 2 x 0.5 x 70400 / 21.5 = 3274.419 psi, x 0.15 / (1 - 0.85 / 1.581711) "
        "= 0.324249, Pf = 1061.728 psi.",
        source=METHOD + f"; depth limit {F101} Sec. 1.8 item 9",
    ),
    dict(
        id="unusual_depth_ratio_above_085_refused",
        channels=("mcp",),
        schema_only="the tool refuses d/t above 0.85; dnv_f101_single_defect computes and flags it outside Sec. 1.8",
        kind="unusual",
        args=dict(LIMIT, defect_depth_in=0.43),
        expected={"refused": True},
        refusal_match="(d/t) must be at most 0.85",
        units={},
        source=f"{F101} Sec. 1.8 item 9: defect depths above 85 % of the wall are outside the method",
        status="confirmed",
        note="d/t = 0.86: the tool must refuse. The function evaluates it and flags it, so the direct channel has no expectation.",
    ),
    closed(
        "nonlinear_long_defect_q_large", "nonlinear", LONG,
        "L = 1000 in (schema maximum): Q = sqrt(1 + 0.31 x (1000 / 3.16228)^2) = sqrt(31001) = 176.071, so "
        "(1 - d/t) / (1 - d/(tQ)) = 0.5 / (1 - 0.5 / 176.071) = 0.501424, close to the long-defect asymptote 1 - d/t: "
        "Pf = 3589.744 x 0.501424 = 1799.984 psi.",
    ),
    closed(
        "unusual_no_defect_equals_intact", "unusual", args(20, 0.5, 0, 0, 70000),
        "d = 0 and L = 0 (allowed together): Q = 1, the depth term is 1/1, Pf = intact = 2 x 0.5 x 70000 / 19.5 = 3589.744 psi.",
    ),
    closed(
        "limit_smts_x80_equality", "limit", args(20, 0.5, 0.25, 10, 90650),
        "SMTS 90,650 psi (X80, 625 MPa) is accepted at equality: intact 2 x 0.5 x 90650 / 19.5 = 4648.718 psi, "
        "Pf = 4648.718 x 0.663954 = 3086.521 psi.",
        source=METHOD + f"; grade limit {F101} Sec. 1.8 item 2 (X80)",
    ),
    dict(
        id="unusual_smts_above_x80_refused",
        channels=("mcp",),
        schema_only="the tool refuses SMTS above X80; dnv_f101_single_defect computes and flags it outside Sec. 1.8",
        kind="unusual",
        args=args(20, 0.5, 0.25, 10, 90651),
        expected={"refused": True},
        refusal_match="smts_psi must be at most 90,650 psi",
        units={},
        source=f"{F101} Sec. 1.8 item 2: line pipe grades above X80 are outside the method",
        status="confirmed",
        note="SMTS 90,651 psi: the tool must refuse. The function evaluates and flags it, so the direct channel has no expectation.",
    ),
    dict(
        id="unusual_diameter_equal_twice_wall_refused",
        direct_expected={"raises": "ValueError", "match": "Invalid geometry"},
        kind="unusual",
        args=args(1.0, 0.5, 0.1, 2, 70000),
        expected={"refused": True},
        refusal_match="outside_diameter_in must exceed twice wall_thickness_in",
        units={},
        source="closed form: D - 2t > 0 is needed for a pipe bore; at D = 2t the bore is zero",
        status="confirmed",
        note="D = 1.0 in = 2 x 0.5 in, zero bore: both channels must refuse. Was a finding (digitalmodel #6250): the "
        "function's geometry check was only t < D, so it computed: sqrt(D t) = 0.707107, Q = sqrt(1 + 0.31 x (2 / 0.707107)^2) = sqrt(3.48) = 1.865476, intact "
        "2 x 0.5 x 70000 / 0.5 = 140,000 psi, capacity 140,000 x 0.8 / (1 - 0.2 / 1.865476) = 125,449.610 psi. Main commit 2a4a66105 "
        "(#6515) refuses a wall of half the diameter or more, so it now passes.",
    ),
    dict(
        id="unusual_wall_above_half_diameter_refused",
        kind="unusual",
        args=args(1.0, 0.6, 0.1, 2, 70000),
        expected={"refused": True},
        refusal_match="outside_diameter_in must exceed twice wall_thickness_in",
        direct_expected={"raises": "ValueError", "match": "Invalid geometry"},
        units={},
        source="closed form: the bore D - 2t must be positive; t > D/2 is not a pipe",
        status="confirmed",
        note="D 1.0 in, t 0.6 in: bore 1.0 - 1.2 = -0.2 in, an impossible section. Both channels must refuse. Was a finding "
        "(digitalmodel #6250): the function checked only D > t (_validate_geometry), so it returned 2 x 0.6 x 70000 / 0.4 = "
        "210,000 psi intact and a capacity. Main commit 2a4a66105 (#6515) refuses it, so it now passes.",
    ),
    dict(
        id="unusual_nan_depth_direct",
        kind="unusual",
        channels=("direct",),
        args=HOT,
        direct_args=dict(HOT, defect_depth_in=float("nan")),
        expected={"raises": "ValueError", "match": "defect depth d=nan must be in"},
        units={},
        source="closed form: a NaN defect depth has no capacity; the function must refuse it",
        status="confirmed",
        note="NaN must raise, not return NaN.",
    ),
    closed(
        "unusual_numpy_integer_inputs_direct", "unusual", INTS,
        "Every input a numpy.int64. D 40, t 2, d 1, L 10, SMTS 70000, 20 degC: sqrt(80) = 8.944272, Q = sqrt(1 + 0.31 x 1.25) "
        "= 1.177922, intact 2 x 2 x 70000 / 38 = 7368.421 psi, x 0.5 / (1 - 0.5 / 1.177922) = 0.868774, Pf = 6401.493 psi.",
        channels=("direct",),
        direct_args=lambda: {k: __import__("numpy").int64(v) for k, v in INTS.items()},
    ),
]


def direct(a):
    from digitalmodel.asset_integrity.dnv_rp_f101 import dnv_f101_single_defect

    r = dnv_f101_single_defect(
        a["outside_diameter_in"],
        a["wall_thickness_in"],
        a["defect_depth_in"],
        a["defect_length_in"],
        a["smts_psi"],
        temperature_c=a["pipe_temperature_c"],
        smts_derating_psi=a.get("smts_reduction_psi"),
    )
    return {
        "capacity_pressure_psi": float(r.capacity_pressure_psi),
        "intact_pressure_psi": float(r.intact_pressure_psi),
        "d_over_t": float(r.d_over_t),
        "Q": float(r.Q),
        "tensile_strength_used_psi": float(r.details["f_u_psi"]),
    }
