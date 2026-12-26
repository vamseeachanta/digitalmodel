"""mudmat_bearing_capacity: independent cases. General bearing capacity with Hansen factors on the effective area, and base sliding."""

import math

TOOL = "mudmat_bearing_capacity"
FUNCTION = "digitalmodel.geotechnical.mudmat.mudmat_bearing_capacity"
UNITS_AND_DEFAULTS = [
    "width_b_m, length_l_m, embedment_depth_m: tool m, function m - agree; B <= L in both (tool cross-check, mudmat.py:189)",
    "submerged_unit_weight_kn_m3: tool kN/m3 (1-15), function kN/m3 (>= 0) - agree; one weight for p0' = gamma' D and the "
    "0.5 gamma' B' Ngamma term in both",
    "vertical_load_kn, horizontal_load_kn, moment_knm: tool kN, kN, kNm, defaults H 0 and M 0; function the same defaults "
    "(mudmat.py:144, 150) - agree",
    "eccentricity_axis: tool default B, function default 'B' - agree; |M| / V is used, the sign of M is ignored in both",
    "undrained_shear_strength_kpa, friction_angle_deg, effective_cohesion_kpa: tool kPa, deg, kPa (c' default 0); function the "
    "same (effective_cohesion_kpa = 0.0) - agree",
    "interface_friction_angle_deg: tool default and maximum friction_angle_deg; function default phi (mudmat.py:250-254) but no "
    "maximum - the delta <= phi check is tool-only",
    "drained-only inputs given with condition undrained (and su with drained): the tool refuses, the function ignores them - "
    "tool-only refusal",
    "tool field names: ultimate_bearing_pressure_kpa and bearing_factors.nc/nq/ngamma are q_ult_kpa and Nc/Nq/Ngamma in the "
    "function; bearing_utilisation, sliding_utilisation and governing_check are tool-only fields",
    "factor set (both): Nq = exp(pi tan phi) tan^2(45 + phi/2), Nc = (Nq - 1)/tan phi (2 + pi undrained), Ngamma = "
    "1.5 (Nq - 1) tan phi; sq = 1 + (B'/L') tan phi, sc = 1 + (B'/L') Nq/Nc, sgamma = 1 - 0.4 B'/L'; dq = 1 + 2 tan phi "
    "(1 - sin phi)^2 k, dc = dq - (1 - dq)/(Nc tan phi), k = min(D/B', 1); undrained sc = 1 + 0.2 B'/L', dc = 1 + 0.4 k and "
    "ic = 0.5 + 0.5 sqrt(1 - H/(A' su)) as a product (the tool states that Brinch Hansen writes the undrained case as a sum)",
    "sources differ on the Hansen sq: tan phi in the USACE EM 1110-1-1905 Hansen example (as the code), sin phi in van Baars "
    "(2016, after De Beer and Brinch Hansen 1970); drained shape values are therefore 'assumed'",
    "D > B': the tool holds k = 1 (with a warning), a stated limitation; the function uses Brinch Hansen's k = arctan(D/B') "
    "there since main commit 43a1ac1f6 (#6073), so the direct channel has its own expectation",
]
DIRECT_FIELDS = {
    "vertical_capacity_kn",
    "sliding_capacity_kn",
    "ultimate_bearing_pressure_kpa",
    "effective_width_m",
    "effective_length_m",
    "effective_area_m2",
    "bearing_factors.nc",
    "bearing_factors.nq",
    "bearing_factors.ngamma",
    "shape_factors.sc",
    "shape_factors.sq",
    "shape_factors.sgamma",
    "depth_factors.dc",
    "depth_factors.dq",
    "inclination_factors.ic",
    "inclination_factors.iq",
    "inclination_factors.igamma",
}


def closed(a, hansen_arctan=False):
    """Independent closed form of the stated method (see UNITS_AND_DEFAULTS), with the base sliding check.

    hansen_arctan: k = arctan(D/B') for D > B' (Brinch Hansen 1970, the function since #6073), not k = 1 (the tool).
    """
    b, length, depth = a["width_b_m"], a["length_l_m"], a["embedment_depth_m"]
    gamma, v = a["submerged_unit_weight_kn_m3"], a["vertical_load_kn"]
    h, m, axis = a.get("horizontal_load_kn", 0), a.get("moment_knm", 0), a.get("eccentricity_axis", "B")
    e = abs(m) / v  # Meyerhof effective area
    bb = b - 2 * e if axis == "B" else b
    ll = length - 2 * e if axis == "L" else length
    area = bb * ll
    short, long_ = min(bb, ll), max(bb, ll)
    r = short / long_
    k = math.atan(depth / short) if hansen_arctan and depth > short else min(depth / short, 1.0)
    if a["condition"] == "undrained":
        c = a["undrained_shear_strength_kpa"]
        nc, nq, ng = 2 + math.pi, 1.0, 0.0
        sc, sq, sg = 1 + 0.2 * r, 1.0, 1.0
        dc, dq = 1 + 0.4 * k, 1.0
        sliding = c * area
        ic, iq, ig = 0.5 + 0.5 * math.sqrt(max(1 - h / (area * c), 0)), 1.0, 1.0
    else:
        c = a.get("effective_cohesion_kpa", 0)
        phi = math.radians(a["friction_angle_deg"])
        t = math.tan(phi)
        nq = math.exp(math.pi * t) * math.tan(math.pi / 4 + phi / 2) ** 2
        nc = (nq - 1) / t
        ng = 1.5 * (nq - 1) * t
        sc, sq, sg = 1 + r * nq / nc, 1 + r * t, 1 - 0.4 * r
        dq = 1 + 2 * t * (1 - math.sin(phi)) ** 2 * k
        dc = dq - (1 - dq) / (nq - 1)
        sliding = v * math.tan(math.radians(a.get("interface_friction_angle_deg", a["friction_angle_deg"]))) + c * area
        x = h / (v + area * c / t)
        iq, ig = (1 - 0.5 * x) ** 5, (1 - 0.7 * x) ** 5
        ic = iq - (1 - iq) / (nq - 1)
    slides = h > sliding * (1 + 1e-9)
    if slides:
        ic = iq = ig = 0.0
    q = c * nc * sc * dc * ic + gamma * depth * nq * sq * dq * iq + 0.5 * gamma * short * ng * sg * ig
    cap = q * area
    ub = v / cap if cap > 0 else None
    us = h / sliding
    return {
        "vertical_capacity_kn": cap,
        "bearing_utilisation": ub,
        "sliding_capacity_kn": sliding,
        "sliding_utilisation": us,
        "governing_check": "sliding" if slides or us > ub else "bearing",
        "ultimate_bearing_pressure_kpa": q,
        "effective_width_m": bb,
        "effective_length_m": ll,
        "effective_area_m2": area,
        "bearing_factors.nc": nc,
        "bearing_factors.nq": nq,
        "bearing_factors.ngamma": ng,
        "shape_factors.sc": sc,
        "shape_factors.sq": sq,
        "shape_factors.sgamma": sg,
        "depth_factors.dc": dc,
        "depth_factors.dq": dq,
        "inclination_factors.ic": ic,
        "inclination_factors.iq": iq,
        "inclination_factors.igamma": ig,
    }


def und(b, length, depth, gamma, v, su, h=None, m=None, axis=None):
    out = dict(width_b_m=b, length_l_m=length, embedment_depth_m=depth, condition="undrained",
               submerged_unit_weight_kn_m3=gamma, vertical_load_kn=v, undrained_shear_strength_kpa=su)
    for key, val in (("horizontal_load_kn", h), ("moment_knm", m), ("eccentricity_axis", axis)):
        if val is not None:
            out[key] = val
    return out


def dra(b, length, depth, gamma, v, phi, c=None, h=None, delta=None):
    out = dict(width_b_m=b, length_l_m=length, embedment_depth_m=depth, condition="drained",
               submerged_unit_weight_kn_m3=gamma, vertical_load_kn=v, friction_angle_deg=phi)
    for key, val in (("effective_cohesion_kpa", c), ("horizontal_load_kn", h), ("interface_friction_angle_deg", delta)):
        if val is not None:
            out[key] = val
    return out


UNITS = {
    "vertical_capacity_kn": "kN",
    "bearing_utilisation": "-",
    "sliding_capacity_kn": "kN",
    "sliding_utilisation": "-",
    "governing_check": "-",
    "ultimate_bearing_pressure_kpa": "kPa",
    "effective_width_m": "m",
    "effective_length_m": "m",
    "effective_area_m2": "m2",
}
UNITS.update({k: "-" for k in DIRECT_FIELDS if "." in k})

EM = "USACE EM 1110-1-1905, Bearing Capacity of Soils (30 Oct 1992)"
UNDRAINED = (
    "closed form: q = su (2 + pi) sc dc ic + gamma' D on A' = B'L', B' = B - 2M/V (Meyerhof effective area, " + EM + " Sec. 4-2b(3), Eqs. 4-4a to 4-4d); "
    "sc = 1 + 0.2 B'/L' (" + EM + " Eq. 4-12 term Ncc,D = Ncw,D [1 + 0.2 B/W]; van Baars, 100 year Prandtl's wedge, Univ. Luxembourg "
    "(2016) Eq. 13.2); Nc = 2 + pi = 5.14 (" + EM + " Table 4-4)"
)
DEPTH_INCL = (
    "; dc = 1 + 0.4 D/B' and ic = 0.5 + 0.5 sqrt(1 - H/(A' su)) as stated by the tool (Brinch Hansen 1970 phi = 0 factors "
    "applied as a product, the DNV Classification Note 30.4 form); not confirmed in a public source here"
)
DRAINED = (
    "closed form: Brinch Hansen (1970) drained factors as in " + EM + " Sec. 4-2d and Sec. 4-5b, Hansen method: Nq = "
    "exp(pi tan phi) tan^2(45 + phi/2), Ngamma = 1.5 (Nq - 1) tan phi (also van Baars 2016 Eq. 9.1), sq = 1 + (B/L) tan phi, "
    "sgamma = 1 - 0.4 B/L, dq = 1 + 2 tan phi (1 - sin phi)^2 D/B, iq = (1 - 0.5 H/V)^5, igamma = (1 - 0.7 H/V)^5; "
    "sc, dc, ic and the c' cot phi term as stated by the tool"
)

TOOL_EXAMPLE = und(4, 8, 0.5, 6, 800, 10, h=100, m=200)
SURFACE = und(4, 8, 0, 6, 800, 10)
EM_EX = dra(3, 6, 2, 8, 1000, 30, h=200)
AXIS_L = und(5, 6, 0, 7, 1000, 20, m=1000, axis="L")
SLIDE_EQ = und(2, 4, 0, 6, 500, 25, h=200)
SLIDE_OVER = und(2, 4, 1, 6, 500, 25, h=201)
COHESIVE = dra(3, 3, 1, 9, 500, 25, c=5, h=100)
DEEP = und(2, 5, 3, 6, 400, 15)
TABLE40 = dra(4, 4, 0, 9, 2000, 40)
TABLE2 = dra(4, 4, 0, 9, 2000, 2, c=10)
DELTA = dra(6, 10, 1, 8, 3000, 35, h=300, delta=20)
INTS = und(4, 8, 0, 6, 800, 10)

CASES = [
    dict(
        id="typical_undrained_surface_vertical",
        kind="typical",
        args=SURFACE,
        expected=closed(SURFACE),
        tol={"rel": 1e-9, "abs": 1e-12},
        units=UNITS,
        source=UNDRAINED,
        status="confirmed",
        note="4 x 8 m mat on the seabed (D 0), su 10 kPa, V 800 kN only. q = 10 x 5.141593 x (1 + 0.2 x 0.5) = 56.5575 kPa, "
        "capacity 56.5575 x 32 = 1809.841 kN, bearing utilisation 800/1809.841 = 0.442028; sliding su A' = 320 kN, "
        "utilisation 0, governing bearing.",
    ),
    dict(
        id="typical_tool_example_inclined_eccentric",
        kind="typical",
        args=TOOL_EXAMPLE,
        expected=closed(TOOL_EXAMPLE),
        tol={"rel": 1e-9},
        units=UNITS,
        source=UNDRAINED + DEPTH_INCL,
        status="assumed",
        note="The tool's example: e = 200/800 = 0.25 m, B' = 3.5, L' 8, A' 28 m2; r 0.4375, k 0.5/3.5 = 0.142857; sc 1.0875, "
        "dc 1.057143; H/(A' su) = 100/280 = 0.357143, ic = 0.5 + 0.5 sqrt(0.642857) = 0.900892. q = 10 x 5.141593 x 1.0875 x "
        "1.057143 x 0.900892 + 6 x 0.5 = 53.2517 + 3.0 = 56.2517 kPa; capacity 1575.047 kN, Ub 0.507921; sliding 280 kN, "
        "Us 0.357143; governing bearing.",
    ),
    dict(
        id="published_em1110_hansen_drained_inclined",
        kind="typical",
        args=EM_EX,
        expected=dict(
            {k: v for k, v in closed(EM_EX).items() if k in ("vertical_capacity_kn", "sliding_capacity_kn",
                                                              "ultimate_bearing_pressure_kpa")},
            **{
                "bearing_factors.nq": 18.40,
                "bearing_factors.ngamma": 15.07,
                "shape_factors.sq": 1.289,
                "shape_factors.sgamma": 0.80,
                "depth_factors.dq": 1.192,
                "inclination_factors.iq": 0.59,
                "inclination_factors.igamma": 0.47,
            },
        ),
        tol={"rel": 1e-9},
        field_tol={
            "bearing_factors.nq": {"abs": 0.005},
            "bearing_factors.ngamma": {"abs": 0.005},
            "shape_factors.sq": {"abs": 0.0005},
            "shape_factors.sgamma": {"abs": 0.005},
            "depth_factors.dq": {"abs": 0.0005},
            "inclination_factors.iq": {"abs": 0.005},
            "inclination_factors.igamma": {"abs": 0.005},
        },
        units=UNITS,
        source="published: " + EM + ", Sec. 4-5b, rectangular footing with inclined load, (3) Hansen method: Nq 18.40, "
        "Ngamma 15.07, zeta_gamma_s 0.80, zeta_gamma_i 0.47, zeta_qs 1.289, zeta_qi 0.59, zeta_qd 1.192; " + DRAINED,
        status="assumed",
        note="EM example: B 3, W 6, D 2 (ft in the EM; the factors are dimensionless, so 3 x 6 x 2 m here), phi' 30, c 0, "
        "T/Q = 2/10 (here H 200, V 1000 kN). Published factors to their printed rounding. The EM's qu 4.69 ksf uses two unit "
        "weights (0.120 and 0.08 kcf), which the tool cannot take, so q is checked by closed form with gamma' 8 kN/m3: "
        "q = 8 x 2 x 18.4011 x 1.288675 x 1.192450 x 0.590490 + 0.5 x 8 x 3 x 15.0698 x 0.8 x 0.470427 = 267.153 + 68.057 = "
        "335.210 kPa, capacity x 18 = 6033.781 kN; sliding 1000 tan 30 = 577.350 kN. Assumed: one source for the factor "
        "set, and sources differ on sq.",
    ),
    dict(
        id="published_em1110_table44_phi40",
        kind="typical",
        args=TABLE40,
        expected={"bearing_factors.nc": 75.31, "bearing_factors.nq": 64.19, "bearing_factors.ngamma": 79.54,
                  "vertical_capacity_kn": closed(TABLE40)["vertical_capacity_kn"]},
        tol={"abs": 0.01},
        field_tol={"vertical_capacity_kn": {"rel": 1e-9}},
        units=UNITS,
        source="published: " + EM + " Table 4-4, phi 40: Nc 75.31, Nq 64.19, Ngamma (Hansen) 79.54; Ngamma = 1.5 (Nq - 1) "
        "tan phi also in van Baars (2016) Eq. 9.1",
        status="assumed",
        note="Square 4 x 4 m on the surface, phi 40, c 0, V 2000: only the gamma term acts. Nq = exp(pi x 0.839100) x "
        "tan^2(65) = 64.1952, Nc 75.3131, Ngamma 79.5406 (table to 2 dp). q = 0.5 x 9 x 4 x 79.5406 x (1 - 0.4) = 859.039 kPa, "
        "capacity 13744.618 kN. Factors confirmed in two sources; the capacity uses sgamma 0.6 (one source), so assumed. "
        "Tolerance 0.01, one unit in the last printed digit: the table prints 64.19 for 64.1952 (truncated, not rounded).",
    ),
    dict(
        id="unusual_small_friction_angle_table44_phi2",
        kind="unusual",
        args=TABLE2,
        expected={"bearing_factors.nc": 5.63, "bearing_factors.nq": 1.20, "bearing_factors.ngamma": 0.01},
        tol={"abs": 0.005},  # half a unit in the last printed digit
        units=UNITS,
        source="published: " + EM + " Table 4-4, phi 2: Nc 5.63, Nq 1.20, Ngamma (Hansen) 0.01",
        status="confirmed",
        note="phi 2 deg near the schema minimum with c' 10 kPa: Nq = exp(pi x 0.034921) x tan^2(46) = 1.19666, "
        "Nc = 0.19666/0.034921 = 5.6316, Ngamma 1.5 x 0.19666 x 0.034921 = 0.0103; Nc stays near 2 + pi. (V 2000 kN exceeds "
        "the 1094 kN capacity: utilisation 1.83, a warning only.)",
    ),
    dict(
        id="limit_eccentricity_along_length_swaps_sides",
        kind="limit",
        args=AXIS_L,
        expected=closed(AXIS_L),
        tol={"rel": 1e-9, "abs": 1e-12},
        units=UNITS,
        source=UNDRAINED,
        status="assumed",
        note="Assumed: the EM gives the effective dimensions as equation images, so B - 2e was read in no second public "
        "source here. 5 x 6 m, M 1000 kNm along L, V 1000: e 1 m, L' = 6 - 2 = 4 m < B' 5 m, so the shorter side is now L': "
        "r = 4/5 = 0.8, sc 1.16, A' 20 m2. q = 20 x 5.141593 x 1.16 = 119.2850 kPa, capacity 2385.699 kN; the result keeps "
        "effective_width_m 5 and effective_length_m 4.",
    ),
    dict(
        id="limit_horizontal_equals_sliding_resistance",
        kind="limit",
        args=SLIDE_EQ,
        expected=closed(SLIDE_EQ),
        tol={"rel": 1e-9, "abs": 1e-12},
        units=UNITS,
        source=UNDRAINED + DEPTH_INCL,
        status="assumed",
        note="2 x 4 m, su 25: su A' = 200 kN = H. Equality does not slide: H/(A' su) = 1, ic = 0.5. q = 25 x 5.141593 x 1.1 x "
        "0.5 = 70.6969 kPa, capacity 565.575 kN, Ub 0.884056, Us 1.0: governing sliding.",
    ),
    dict(
        id="nonlinear_base_slides_capacity_zero",
        kind="nonlinear",
        args=SLIDE_OVER,
        expected=dict(closed(SLIDE_OVER), bearing_utilisation=None),
        tol={"rel": 1e-9, "abs": 1e-12},
        units=UNITS,
        source="closed form: a horizontal load above the base sliding resistance su A' cannot be carried; the tool and function "
        "state that the bearing capacity is then zero",
        status="confirmed",
        note="H 201 > su A' = 200 kN: the base slides, all inclination factors 0, q = 0 (the gamma' D term also carries iq = 0), "
        "capacity 0, bearing utilisation null, Us 1.005, governing sliding. The jump from 565.6 kN at H = 200 is the "
        "non-linearity.",
    ),
    dict(
        id="nonlinear_drained_cohesive_inclined_power_five",
        kind="nonlinear",
        args=COHESIVE,
        expected=closed(COHESIVE),
        tol={"rel": 1e-9},
        units=UNITS,
        source=DRAINED,
        status="assumed",
        note="3 x 3 m, D 1, phi 25, c' 5, gamma' 9, V 500, H 100. Nq 10.662142, Nc 20.720531, Ngamma 6.758296; r 1: sc 1.514569, "
        "sq 1.466308, sgamma 0.6; k 1/3: dq 1.103635, dc 1.103635 + 0.103635/9.662142 = 1.114361. H/(V + A' c' cot phi) = "
        "100/(500 + 45/0.466308) = 0.167644; iq = (1 - 0.083822)^5 = 0.645505, igamma = (1 - 0.117351)^5 = 0.535724, "
        "ic = 0.645505 - 0.354495/9.662142 = 0.608816. q = 106.4564 + 100.2391 + 29.3267 = 236.0222 kPa, capacity "
        "2124.200 kN; sliding 500 tan 25 + 45 = 278.154 kN.",
    ),
    dict(
        id="limit_embedment_above_width_depth_factor_held",
        kind="limit",
        args=DEEP,
        expected=closed(DEEP),
        direct_expected={k: v for k, v in closed(DEEP, hansen_arctan=True).items() if k in DIRECT_FIELDS},
        tol={"rel": 1e-9, "abs": 1e-12},
        units=UNITS,
        source=UNDRAINED + DEPTH_INCL + "; tool: k held at 1 for D > B' as it states; function: Brinch Hansen 1970 "
        "k = arctan(D/B') (#6073)",
        status="assumed",
        note="2 x 5 m at D 3 m > B' 2: k = min(1.5, 1) = 1, dc 1.4 (Hansen's arctan(1.5) = 0.982794 would give 1.393117). "
        "q = 15 x 5.141593 x 1.08 x 1.4 + 6 x 3 = 116.6113 + 18 = 134.6113 kPa, capacity 1346.113 kN (tool). The function, since main commit 43a1ac1f6 (#6073), uses k = "
        "arctan(1.5) = 0.982794, dc 1.393117: q = 116.0381 + 18 = 134.0381 kPa, capacity 1340.381 kN.",
    ),
    dict(
        id="typical_drained_interface_angle_below_phi",
        kind="typical",
        args=DELTA,
        expected=closed(DELTA),
        tol={"rel": 1e-9},
        units=UNITS,
        source=DRAINED + "; sliding V tan delta + c' A'",
        status="assumed",
        note="6 x 10 m, D 1, phi 35, delta 20, c' 0, gamma' 8, V 3000, H 300. Sliding 3000 tan 20 = 1091.911 kN, Us 0.274748. "
        "Nq 33.296091, Ngamma 33.920950; H/V 0.1: iq 0.95^5 = 0.773781, igamma 0.93^5 = 0.695688; q = 305.126 + 430.435 = "
        "735.561 kPa, capacity 44133.663 kN.",
    ),
    dict(
        id="unusual_width_above_length_refused",
        kind="unusual",
        args=und(8, 4, 0, 6, 800, 10),
        expected={"refused": True},
        refusal_match="width_b_m must be at most length_l_m",
        direct_expected={"raises": "ValueError", "match": "width_b_m must be the shorter plan dimension"},
        units={},
        source="tool and function contract: B is the shorter plan dimension (B <= L)",
        status="confirmed",
        note="B 8 > L 4: both channels must refuse.",
    ),
    dict(
        id="unusual_eccentricity_half_width_overturns",
        kind="unusual",
        args=und(4, 8, 0, 6, 800, 10, m=1600),
        expected={"refused": True},
        refusal_match="must be less than half the plan dimension along eccentricity_axis",
        direct_expected={"raises": "ValueError", "match": "load eccentricity falls outside the base"},
        units={},
        source="closed form: B' = B - 2M/V = 4 - 2 x 2 = 0, no effective area (Meyerhof)",
        status="confirmed",
        note="e = 1600/800 = 2 m = B/2: the resultant is at the edge; both channels must refuse.",
    ),
    dict(
        id="unusual_interface_angle_above_phi_refused",
        channels=("mcp",),
        schema_only="the tool refuses an interface angle above phi; the function computes with it",
        kind="unusual",
        args=dra(4, 8, 0, 9, 800, 30, delta=35),
        expected={"refused": True},
        refusal_match="interface_friction_angle_deg must be at most friction_angle_deg",
        units={},
        source="tool cross-check: interface_friction_angle_deg at most friction_angle_deg",
        status="confirmed",
        note="delta 35 > phi 30: the tool must refuse. The function has no such check, so no direct expectation.",
    ),
    dict(
        id="unusual_nan_strength_direct",
        kind="unusual",
        channels=("direct",),
        args=SURFACE,
        direct_args=dict(SURFACE, undrained_shear_strength_kpa=float("nan")),
        expected={"raises": "ValueError", "match": "undrained_shear_strength_kpa must be a finite number"},
        units={},
        source="closed form: a NaN strength has no capacity; the function should refuse it",
        status="confirmed",
        note="NaN su must raise, not return NaN.",
    ),
    dict(
        id="unusual_numpy_integer_inputs_direct",
        kind="unusual",
        channels=("direct",),
        args=INTS,
        direct_args=lambda: {k: (__import__("numpy").int64(v) if isinstance(v, int) else v) for k, v in INTS.items()},
        expected=closed(INTS),
        tol={"rel": 1e-9, "abs": 1e-12},
        units=UNITS,
        source=UNDRAINED,
        status="confirmed",
        note="As typical_undrained_surface_vertical with every number a numpy.int64: q 56.5575 kPa, capacity 1809.841 kN.",
    ),
]


def direct(a):
    from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity

    keys = ("horizontal_load_kn", "moment_knm", "eccentricity_axis", "undrained_shear_strength_kpa", "friction_angle_deg",
            "effective_cohesion_kpa", "interface_friction_angle_deg")
    r = mudmat_bearing_capacity(
        a["width_b_m"],
        a["length_l_m"],
        a["embedment_depth_m"],
        a["condition"],
        a["submerged_unit_weight_kn_m3"],
        a["vertical_load_kn"],
        **{k: a[k] for k in keys if k in a},
    )
    return {
        "vertical_capacity_kn": float(r.vertical_capacity_kn),
        "sliding_capacity_kn": float(r.sliding_capacity_kn),
        "ultimate_bearing_pressure_kpa": float(r.q_ult_kpa),
        "effective_width_m": float(r.effective_width_m),
        "effective_length_m": float(r.effective_length_m),
        "effective_area_m2": float(r.effective_area_m2),
        "bearing_factors": {"nc": float(r.Nc), "nq": float(r.Nq), "ngamma": float(r.Ngamma)},
        "shape_factors": {k: float(v) for k, v in r.shape_factors.items()},
        "depth_factors": {k: float(v) for k, v in r.depth_factors.items()},
        "inclination_factors": {k: float(v) for k, v in r.inclination_factors.items()},
    }
