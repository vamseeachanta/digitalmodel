"""pile_axial_capacity_clay: independent cases. API alpha method for driven piles in clay, Q = alpha su pi D L + Qp."""

import math

TOOL = "pile_axial_capacity_clay"
FUNCTION = (
    "digitalmodel.geotechnical.pile_capacity.alpha_method_capacity "
    "(tip from digitalmodel.geotechnical.piles.tip_resistance)"
)
UNITS_AND_DEFAULTS = [
    "outside_diameter_m: tool m, function D m - agree",
    "embedded_length_m: tool m, function L m - agree",
    "undrained_shear_strength_kpa: tool kPa, function Su kPa - agree",
    "effective_overburden_kpa: tool kPa ('shaft average'), function sigma_v kPa - agree; one value for the whole shaft in both",
    "bearing_capacity_factor: tool default 9, function Nc default DEFAULT_NC = 9.0 (piles.py:25) - agree",
    "wall_thickness_m / tip_condition: tool needs exactly one, no default; function tip_resistance raises unless exactly one "
    "is given (piles.py:329) - agree",
    "tool limits 0.3-3 m, 10-100 m, 10-200 kPa, 10-500 kPa are the 'typical ranges' of piles.validate_pile_inputs (piles.py:28-31); "
    "alpha_method_capacity does not call it, so the function computes outside them - tool-only refusal",
    "tool field names differ: shaft_friction_kn / unit_shaft_friction_kpa (tool) are skin_friction_kn / unit_skin_friction_kpa "
    "(function); strength_ratio and unit_end_bearing_kpa are tool-only fields",
    "the internal unit friction of an unplugged pile equals the outer one in both (stated by the tool and in tip_resistance)",
]
DIRECT_FIELDS = {
    "total_capacity_kn",
    "shaft_friction_kn",
    "end_bearing_kn",
    "alpha",
    "unit_shaft_friction_kpa",
    "tip_condition",
}


def alpha_of(psi):
    """API alpha: 0.5 psi^-0.5 for psi <= 1, 0.5 psi^-0.25 for psi > 1, at most 1."""
    return min(0.5 * psi ** (-0.5) if psi <= 1 else 0.5 * psi ** (-0.25), 1.0)


def closed(a):
    """Independent closed form: Q = f pi D L + Qp, f = alpha su, q = Nc su; open pile: lesser of plugged and unplugged."""
    d, length, su = a["outside_diameter_m"], a["embedded_length_m"], a["undrained_shear_strength_kpa"]
    nc = a.get("bearing_capacity_factor", 9)
    psi = su / a["effective_overburden_kpa"]
    alpha = alpha_of(psi)
    f = alpha * su
    shaft = f * math.pi * d * length
    q = nc * su
    gross = q * math.pi * d * d / 4
    tip = a.get("tip_condition")
    if tip == "open_lower_bound":
        qp, basis = min(gross, shaft), "open-ended, wall not given: lower bound for any wall"
    elif tip is not None:
        qp, basis = gross, f"{tip} (stated by the caller)"
    else:
        di = d - 2 * a["wall_thickness_m"]
        unplugged = q * math.pi * (d * d - di * di) / 4 + f * math.pi * di * length  # annulus + internal friction
        qp, basis = (unplugged, "unplugged") if unplugged < gross else (gross, "plugged")
    return {
        "total_capacity_kn": shaft + qp,
        "shaft_friction_kn": shaft,
        "end_bearing_kn": qp,
        "alpha": alpha,
        "unit_shaft_friction_kpa": f,
        "strength_ratio": psi,
        "unit_end_bearing_kpa": q,
        "tip_condition": basis,
    }


def args(d, length, su, sv, nc=None, wall=None, tip=None):
    out = dict(outside_diameter_m=d, embedded_length_m=length, undrained_shear_strength_kpa=su, effective_overburden_kpa=sv)
    if nc is not None:
        out["bearing_capacity_factor"] = nc
    if wall is not None:
        out["wall_thickness_m"] = wall
    if tip is not None:
        out["tip_condition"] = tip
    return out


UNITS = {
    "total_capacity_kn": "kN",
    "shaft_friction_kn": "kN",
    "end_bearing_kn": "kN",
    "alpha": "-",
    "unit_shaft_friction_kpa": "kPa",
    "strength_ratio": "-",
    "unit_end_bearing_kpa": "kPa",
    "tip_condition": "-",
}
METHOD = (
    "closed form: API alpha method, API RP 2GEO (1st ed. 2011) Sec. 8.1.3 (as API RP 2A-WSD 21st ed. 2000 Sec. 6.4.2): "
    "alpha = 0.5 psi^-0.5 (psi <= 1), 0.5 psi^-0.25 (psi > 1), alpha <= 1, psi = su/sigma_v'; q = 9 su; formula as given "
    "in the Cathie Group OPILE manual, Axial Clay Methods (CLAYAPI, API WSD 2000) and in the cbytt.com pile capacity guide (API RP 2GEO)"
)
PLUG = (
    "; open-ended tip: plugged Qp = q pi D^2/4, unplugged = q on the wall annulus + internal shaft friction, the lesser governs, "
    "API RP 2GEO Sec. 8.1.2 as described in T.M. Joseph, Axial Response of Offshore Jacket Piles Supporting Wind Turbines, "
    "EngD thesis, University of Oxford (2018), Sec. 2.5.1, Eqs. (9)-(10) (one source only)"
)

EXAMPLE = args(1, 30, 60, 150, wall=0.025)  # the tool's own example inputs
CLOSED = args(0.9, 40, 100, 200, tip="closed")
KNEE = args(1.2, 50, 100, 100, tip="plugged")
STIFF = args(2, 60, 200, 50, tip="closed")
CAP_EDGE = args(0.6, 20, 25, 100, tip="closed")
CAPPED = args(0.5, 15, 10, 500, tip="closed")
UNPLUGGED = args(3, 10, 200, 50, wall=0.03)
LOWER = args(3, 10, 200, 50, tip="open_lower_bound")
NC12 = args(1.5, 45, 80, 160, nc=12, tip="closed")
MINIMA = args(0.3, 10, 10, 10, nc=5, tip="closed")
INTS = args(1, 30, 60, 150, tip="closed")
INT_WALL = args(3, 10, 200, 50, wall=1)

CASES = [
    dict(
        id="typical_tool_example_open_wall_plugs",
        kind="typical",
        args=EXAMPLE,
        expected=closed(EXAMPLE),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD + PLUG,
        status="assumed",
        note="The tool's example: D 1 m, L 30 m, su 60 kPa, sigma_v' 150 kPa, t 0.025 m. psi 0.4, alpha 0.5 x 0.4^-0.5 = 0.790569, "
        "f 47.4342 kPa, shaft 47.4342 x pi x 1 x 30 = 4470.565 kN. q 540 kPa, plugged 540 x pi/4 = 424.115 kN; unplugged: "
        "annulus 540 x pi (1 - 0.95^2)/4 = 41.351 + internal 47.4342 x pi x 0.95 x 30 = 4247.036 = 4288.388 kN > 424.115, so "
        "plugged governs; Q = 4894.680 kN. No published worked example of the API clay method with all inputs was found; "
        "assumed because the plug rule was found in one public source only.",
    ),
    dict(
        id="typical_closed_tip_psi_half",
        kind="typical",
        args=CLOSED,
        expected=closed(CLOSED),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="D 0.9 m, L 40 m, su 100, sigma_v' 200 kPa, closed. psi 0.5, alpha 0.5 x 0.5^-0.5 = 0.707107, f 70.7107 kPa, "
        "shaft 70.7107 x pi x 0.9 x 40 = 7997.189 kN; Qp 900 x pi x 0.81/4 = 572.555 kN; Q = 8569.745 kN.",
    ),
    dict(
        id="limit_psi_equals_one_knee",
        kind="limit",
        args=KNEE,
        expected=closed(KNEE),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="su = sigma_v' = 100 kPa: psi 1, both branches give 0.5 x 1 = 0.5 (the curve is continuous at the knee). "
        "D 1.2 m, L 50 m, stated plugged: f 50 kPa, shaft 50 x pi x 1.2 x 50 = 9424.778 kN, Qp 900 x pi x 1.44/4 = 1017.876 kN, "
        "Q = 10442.654 kN.",
    ),
    dict(
        id="nonlinear_overconsolidated_psi_four",
        kind="nonlinear",
        args=STIFF,
        expected=closed(STIFF),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="psi 200/50 = 4 > 1: alpha = 0.5 x 4^-0.25 = 0.353553 (the -0.5 branch would give 0.25). f 70.7107 kPa, "
        "shaft 70.7107 x pi x 2 x 60 = 26657.298 kN, Qp 1800 x pi = 5654.867 kN, Q = 32312.164 kN. psi > 3 also draws the "
        "tool's warning.",
    ),
    dict(
        id="limit_alpha_reaches_cap_psi_quarter",
        kind="limit",
        args=CAP_EDGE,
        expected=closed(CAP_EDGE),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="psi 25/100 = 0.25: 0.5 x 0.25^-0.5 = 1.0 exactly, the cap. f 25 kPa, shaft 25 x pi x 0.6 x 20 = 942.478 kN, "
        "Qp 225 x pi x 0.36/4 = 63.617 kN, Q = 1006.095 kN.",
    ),
    dict(
        id="nonlinear_alpha_capped_soft_clay",
        kind="nonlinear",
        args=CAPPED,
        expected=closed(CAPPED),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="psi 10/500 = 0.02: uncapped 0.5 x 0.02^-0.5 = 3.5355, capped to 1.0, so f = su = 10 kPa. "
        "Shaft 10 x pi x 0.5 x 15 = 235.619 kN, Qp 90 x pi x 0.25/4 = 17.671 kN, Q = 253.291 kN.",
    ),
    dict(
        id="nonlinear_thin_wall_unplugged_governs",
        kind="nonlinear",
        args=UNPLUGGED,
        expected=closed(UNPLUGGED),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD + PLUG,
        status="assumed",
        note="Short, wide pile in stiff clay: D 3 m, L 10 m, t 0.03 m, su 200, sigma_v' 50. alpha 0.353553, f 70.7107, "
        "shaft 70.7107 x pi x 3 x 10 = 6664.324 kN. Plugged 1800 x pi x 9/4 = 12723.450 kN; unplugged: Di 2.94 m, annulus "
        "1800 x pi (9 - 8.6436)/4 = 503.849 + internal 70.7107 x pi x 2.94 x 10 = 6531.038 = 7034.887 kN < plugged: "
        "'unplugged', Q = 13699.211 kN. The switch of branch is the non-linearity.",
    ),
    dict(
        id="limit_open_lower_bound_takes_shaft",
        kind="limit",
        args=LOWER,
        expected=closed(LOWER),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD + PLUG + "; lower bound for an unknown wall = min(plugged, outer shaft) (the unplugged value tends to the "
        "outer shaft friction as t -> 0)",
        status="assumed",
        note="Same pile, wall not given: Qp = min(12723.450, 6664.324) = 6664.324 kN (as t -> 0 the unplugged value -> "
        "0 + 6664.324). Q = 13328.649 kN.",
    ),
    dict(
        id="limit_bearing_factor_twelve",
        kind="limit",
        args=NC12,
        expected=closed(NC12),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD + "; Nc at the tool's upper limit 12",
        status="confirmed",
        note="Nc 12 (schema maximum): q 960 kPa, Qp 960 x pi x 2.25/4 = 1696.460 kN. psi 0.5, alpha 0.707107, f 56.5685, "
        "shaft 56.5685 x pi x 1.5 x 45 = 11995.784 kN; Q = 13692.244 kN.",
    ),
    dict(
        id="limit_all_lower_schema_limits",
        kind="limit",
        args=MINIMA,
        expected=closed(MINIMA),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="Every input at its schema minimum: D 0.3, L 10, su 10, sigma_v' 10, Nc 5. psi 1, alpha 0.5, f 5 kPa, "
        "shaft 5 x pi x 0.3 x 10 = 47.124 kN, Qp 50 x pi x 0.09/4 = 3.534 kN, Q = 50.658 kN.",
    ),
    dict(
        id="unusual_wall_and_tip_condition_refused",
        kind="unusual",
        args=dict(EXAMPLE, tip_condition="closed"),
        expected={"refused": True},
        refusal_match="give either wall_thickness_m for an open-ended pile, or tip_condition",
        direct_expected={"raises": "ValueError", "match": "give wall_thickness_m for an open-ended pile, or tip_condition"},
        units={},
        source="tool and tip_resistance contract: give exactly one of wall_thickness_m and tip_condition (API RP 2GEO Sec. 8.1.2, "
        "an open-ended pile is not taken as plugged by default)",
        status="confirmed",
        note="Both a wall and a stated tip: the tool must refuse and the function must raise.",
    ),
    dict(
        id="unusual_wall_half_diameter_refused",
        kind="unusual",
        args=args(0.5, 20, 50, 100, wall=0.25),
        expected={"refused": True},
        refusal_match="wall_thickness_m must be less than half of outside_diameter_m",
        direct_expected={"raises": "ValueError", "match": "wall_thickness_m must be less than half the pile diameter"},
        units={},
        source="closed form: a tube wall t must be less than D/2; t = D/2 is a solid section with no inside",
        status="confirmed",
        note="t 0.25 m on D 0.5 m (both within the tool's limits): 2t = D, inner diameter 0. Both channels must refuse.",
    ),
    dict(
        id="unusual_strength_above_schema_refused",
        channels=("mcp",),
        schema_only="the tool's schema maximum on undrained shear strength; alpha_method_capacity has no upper limit and computes",
        kind="unusual",
        args=args(1, 30, 250, 150, tip="closed"),
        expected={"refused": True},
        refusal_match="undrained_shear_strength_kpa: must be at most 200 kPa",
        units={},
        source="tool schema: undrained_shear_strength_kpa maximum 200 (piles._RANGE_SU_KPA)",
        status="confirmed",
        note="su 250 kPa is outside the tool's range; the tool must refuse. alpha_method_capacity does not check the range, "
        "so the direct channel has no expectation here.",
    ),
    dict(
        id="unusual_nan_diameter_direct",
        kind="unusual",
        channels=("direct",),
        args=CLOSED,
        direct_args=dict(CLOSED, outside_diameter_m=float("nan")),
        expected={"raises": "ValueError", "match": "D must be finite"},
        known_gap={"direct": "digitalmodel#5988"},
        units={},
        source="closed form: a NaN diameter has no capacity; the function should refuse it (it refuses NaN L, Nc, sigma_v and su)",
        status="confirmed",
        note="NaN must raise, not return NaN capacities. Finding: alpha_method_capacity checks L, Nc and sigma_v "
        "(pile_capacity.py:74-82) and end_bearing_clay checks su, but nothing checks D; with a stated tip, tip_resistance "
        "does not either (piles.py:335-341), so the function returns NaN total, shaft and end bearing. The tool refuses "
        "NaN through its schema (JSON has no NaN).",
    ),
    dict(
        id="unusual_nan_strength_direct",
        kind="unusual",
        channels=("direct",),
        args=CLOSED,
        direct_args=dict(CLOSED, undrained_shear_strength_kpa=float("nan")),
        expected={"raises": "ValueError", "match": "undrained_shear_strength_kpa must be finite"},
        units={},
        source="closed form: a NaN strength has no capacity; the function should refuse it",
        status="confirmed",
        note="NaN su must raise.",
    ),
    dict(
        id="unusual_numpy_integer_inputs_direct",
        kind="unusual",
        channels=("direct",),
        args=INTS,
        direct_args=lambda: {
            k: (__import__("numpy").int64(v) if isinstance(v, int) else v) for k, v in INTS.items()
        },
        expected=closed(INTS),
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD,
        status="confirmed",
        note="D 1, L 30, su 60, sigma_v' 150 as numpy.int64, closed tip: psi 0.4, alpha 0.790569, shaft 4470.565 kN, "
        "Qp 424.115 kN, Q 4894.680 kN, the same as plain numbers.",
    ),
    dict(
        id="unusual_numpy_integer_wall_direct",
        kind="unusual",
        channels=("direct",),
        args=INT_WALL,
        direct_args=lambda: {k: __import__("numpy").int64(v) for k, v in INT_WALL.items()},
        expected=closed(INT_WALL),
        known_gap={"direct": "digitalmodel#5987"},
        tol={"rel": 1e-9},
        units=UNITS,
        source=METHOD + PLUG,
        status="assumed",
        note="Every input a numpy.int64, with an integer wall: D 3, L 10, t 1, su 200, sigma_v' 50 (plain ints are accepted). "
        "alpha 0.353553, f 70.7107, shaft 6664.324 kN; plugged 12723.450 kN; unplugged 1800 x pi x (9 - 1)/4 = 11309.734 + "
        "70.7107 x pi x 1 x 10 = 2221.441 = 13531.175 kN > plugged: 'plugged', Q = 19387.775 kN. Finding: piles._finite "
        "(piles.py:87) accepts only int and float, so tip_resistance raises 'wall_thickness_m must be a finite number, got 1' "
        "for numpy.int64(1) while plain 1 works. Direct only: the tool's wall limit is 0.25 m, so a JSON integer wall is "
        "out of its range.",
    ),
]


def direct(a):
    from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity

    kwargs = {}
    if "bearing_capacity_factor" in a:
        kwargs["Nc"] = a["bearing_capacity_factor"]
    r = alpha_method_capacity(
        a["outside_diameter_m"],
        a["embedded_length_m"],
        a["undrained_shear_strength_kpa"],
        a["effective_overburden_kpa"],
        wall_thickness_m=a.get("wall_thickness_m"),
        tip_condition=a.get("tip_condition"),
        **kwargs,
    )
    return {
        "total_capacity_kn": float(r.total_capacity_kn),
        "shaft_friction_kn": float(r.skin_friction_kn),
        "end_bearing_kn": float(r.end_bearing_kn),
        "alpha": float(r.alpha),
        "unit_shaft_friction_kpa": float(r.unit_skin_friction_kpa),
        "tip_condition": r.tip_condition,
    }
