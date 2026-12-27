"""Worked example: a generic Supramax-size bulk carrier at two breasting dolphins and two spudded barges.

One berth mooring calculation that runs the berth modules together, in order:

1. line_strength: ship design MBL from the side area (IMO MSC.1/Circ.1175/Rev.2).
2. berth_geometry: every line from its chock, at every water level and draft.
3. hull_contact: does the line leave the ship clear of the hull?
4. chock_schematic: the angle construction of the steepest line.
5. rope.csv through berth_stiffness: PP/PET 80 t against HMPE 80 t with a tail.
6. berth_pretension: pretension balanced inside 5 to 10 % of MBL, target 7.5 %.
7. berth_static: offset, line tensions and fender reactions under a steady off-berth wind.
8. berth_limits: line, brake and vertical angle utilisation.
9. spud_pile: what the barge lines do to the spuds.
10. berth_stiffness: surge, sway and yaw stiffness and natural periods.

Every input below is made up and generic; no ship, berth or project is described. Values taken from a
standard carry their clause and page. Values marked ILLUSTRATIVE are assumptions of this example.

Run from the repository root:

    python examples/mooring/berth_worked_example.py           # print the key numbers
    python examples/mooring/berth_worked_example.py --write   # also write the HTML report
"""

from __future__ import annotations

import argparse
import math
from dataclasses import dataclass
from html import escape
from pathlib import Path

from digitalmodel.code_sensitivity.report import _CSS, _table
from digitalmodel.reporting import ReportRenderer
from digitalmodel.subsea.mooring_analysis.berth_geometry import Body, Condition, LineSpec, line_geometry, sweep
from digitalmodel.subsea.mooring_analysis.berth_limits import MEG4_EXAMPLE_LIMITS, Limit, Limits, check_lines
from digitalmodel.subsea.mooring_analysis.berth_pretension import BerthLine, balance_pretension
from digitalmodel.subsea.mooring_analysis.berth_static import (
    ExternalLoad,
    LoadStrain,
    SolverFender,
    SolverLine,
    solve_berth,
)
from digitalmodel.subsea.mooring_analysis.berth_stiffness import (
    Fender,
    ShipMass,
    StiffLine,
    berth_stiffness,
    line_stiffness,
    natural_periods,
    nearest_rope_by_mbl,
    smallest_rope_with_mbl,
)
from digitalmodel.subsea.mooring_analysis.chock_schematic import LeadGeometry, chock_schematic_svg
from digitalmodel.subsea.mooring_analysis.hull_contact import line_hull_contact
from digitalmodel.subsea.mooring_analysis.line_strength import head_stern_breast_lines, ship_design_mbl
from digitalmodel.subsea.mooring_analysis.spud_pile import RoundTube, Sourced, free_length_m, spud_response

REPORT = Path(__file__).resolve().parents[2] / "docs" / "domains" / "mooring" / "berth-worked-example.html"
KN_PER_TONNE = 9.80665
ILLUSTRATIVE = "ILLUSTRATIVE assumption of this example, not from a standard"

# ------------------------------------------------------------------ ship (body axes: x forward of midship, y to
# port, z above keel; metres). Moored port side to; at heading 0 the port side faces the berth (+y).
DEADWEIGHT_T = 58000.0
DECK_M = 18.0  # moulded depth at the side
CHOCK_Z_M = DECK_M + 0.7  # chock opening 0.7 m above deck: typical value named in chock_schematic, not a standard
SIDE_Y_M = 16.15  # half beam of the parallel body
SIDE_AREA_M2 = 2900.0  # side area above water at ballast draft, ILLUSTRATIVE
DRAFTS = {"ballast": Condition(6.0, 0.5), "laden": Condition(12.5, 0.0)}  # draft at midship (m), trim by stern (deg)
WATER_LEVELS_M = {"LAT": 0.0, "MSL": 1.0, "MHWS": 2.0}  # above chart datum, ILLUSTRATIVE
BARGE_DRAFT_M = 2.5

# Deck-edge outline in plan, counter-clockwise: transom, parallel body, bow.
_HALF = [(-95.0, 12.0), (-88.0, 15.5), (-70.0, SIDE_Y_M), (60.0, SIDE_Y_M), (75.0, 14.5), (85.0, 10.5), (92.0, 5.5)]
OUTLINE = [(x, -y) for x, y in _HALF] + [(96.0, 0.0)] + [(x, y) for x, y in reversed(_HALF)]

CHOCKS = {  # plan position on the deck edge, chock opening height
    "head": (85.0, 10.5),
    "fwd_breast": (75.0, 14.5),
    "fwd_spring": (60.0, SIDE_Y_M),
    "aft_spring": (-70.0, SIDE_Y_M),
    "aft_breast": (-88.0, 15.5),
    "stern": (-95.0, 12.0),
}

SHIP = Body("ship", 0.0, 0.0, 0.0, {k: (x, y, CHOCK_Z_M) for k, (x, y) in CHOCKS.items()})
# Two breasting dolphins with quick-release hooks 5.5 m above chart datum; fender faces on the ship's side line.
DOLPHINS = Body("dolphins", 0.0, 0.0, 0.0, {"hook_fwd": (32.0, 21.5, 5.5), "hook_aft": (-32.0, 21.5, 5.5)},
                floating=False)
# Two spudded deck barges, bitts 4.5 m above keel (4.0 m deck + 0.5 m bitt).
BARGE_FWD = Body("barge_fwd", 110.0, 43.0, 0.0, {"bitt_aft": (-15.0, -7.0, 4.5), "bitt_fwd": (15.0, -7.0, 4.5)})
BARGE_AFT = Body("barge_aft", -110.0, 43.0, 0.0, {"bitt_fwd": (15.0, -7.0, 4.5), "bitt_aft": (-15.0, -7.0, 4.5)})
BODIES = (SHIP, DOLPHINS, BARGE_FWD, BARGE_AFT)

LINE_MBL_T = 80.0
LINE_MBL_KN = LINE_MBL_T * KN_PER_TONNE
LINES = (  # name, chock, far body, fitting, number of lines
    ("Head", "head", "barge_fwd", "bitt_fwd", 3),
    ("Forward breast", "fwd_breast", "barge_fwd", "bitt_aft", 2),
    ("Forward spring", "fwd_spring", "dolphins", "hook_aft", 2),
    ("Aft spring", "aft_spring", "dolphins", "hook_fwd", 2),
    ("Aft breast", "aft_breast", "barge_aft", "bitt_fwd", 2),
    ("Stern", "stern", "barge_aft", "bitt_aft", 3),
)
SPECS = tuple(LineSpec(n, "ship", c, b, f, LINE_MBL_KN, k) for n, c, b, f, k in LINES)

# Pretension: PIANC MarCom WG 153B (2022), chapter 7, p. 7-166 (assumed: clause not confirmed) gives 5 to 10 % of MBL as typical; target the middle.
PRETENSION_RANGE_PERCENT = (5.0, 10.0)
PRETENSION_TARGET_PERCENT = 7.5

# Fenders on the dolphins: one generic reaction curve (deflection m, reaction kN), ILLUSTRATIVE.
FENDER_X_M = (32.0, -32.0)
FENDER_CURVE = ((0.0, 0.0), (0.25, 900.0), (0.5, 1600.0), (0.75, 2000.0), (1.0, 2300.0))

# Steady load: 60 kn beam wind off the berth (OCIMF MEG4 (2018) standard environmental criteria, section 2) on the
# ballast side area with a lateral force coefficient of 0.9 (ILLUSTRATIVE; take the coefficient from MEG4
# appendix A for a project), plus 100 kN along the berth toward the bow (ILLUSTRATIVE current).
WIND_SPEED_M_S = 60.0 * 0.514444
AIR_DENSITY = 1.225
LATERAL_COEFFICIENT = 0.9
ALONG_BERTH_KN = 100.0

# Limits: OCIMF MEG4 (2018) values held in berth_limits; read the book before citing them.
LIMITS = Limits(
    line_fraction_of_mbl=MEG4_EXAMPLE_LIMITS["line_fraction_synthetic"],
    brake_fraction_of_ship_mbl=MEG4_EXAMPLE_LIMITS["brake_fraction_of_ship_mbl"],
    ship_design_mbl_kn=Limit(ship_design_mbl(SIDE_AREA_M2),
                             "IMO MSC.1/Circ.1175/Rev.2, annex, appendix A, 3.2.1: 0.1 A1 + 350 kN"),
    vertical_angle_deg=MEG4_EXAMPLE_LIMITS["vertical_angle_deg"],
)

TAIL_LENGTH_M = 11.0
TAIL_MBL_FACTOR = 1.25  # tail over line breaking load, low end of OCIMF MEG4 (2018) figure 1.3, pp. 8-9

# Spuds: two per barge. Every input carries its source label; none is from a standard.
SPUD_TUBE = RoundTube(1.2, 0.040)
SPUDS_PER_BARGE = 2
SPUD_GUIDE_ABOVE_KEEL_M = 4.0
MUDLINE_M = -14.0
SPUD_FIXITY = Sourced(5.0, ILLUSTRATIVE + "; take the depth to fixity from the site soil data")
SPUD_MODULUS = Sourced(2.0e8, "steel, about 200 GPa; " + ILLUSTRATIVE)
SPUD_CLEARANCE = Sourced(0.05, "guide clearance; " + ILLUSTRATIVE)

# Mass for natural periods, ballast condition. ILLUSTRATIVE fractions; use draft- and depth-specific added mass.
DISPLACEMENT_T = 30000.0
ADDED = {"surge": 0.1, "sway": 0.8, "yaw": 0.5}
GYRADIUS_M = 47.5  # 0.25 x 190 m


# ------------------------------------------------------------------ calculation


def ropes():
    """PP/PET 80 t and HMPE 80 t from rope.csv; the HMPE line gets a PP/PET tail 1.25 x stronger."""
    pp = nearest_rope_by_mbl(LINE_MBL_KN, material="pp_pet")
    hm = nearest_rope_by_mbl(LINE_MBL_KN, material="hmpe")
    tail = smallest_rope_with_mbl(TAIL_MBL_FACTOR * hm.mbl_kn, material="pp_pet")
    return {"PP/PET 80 t": (pp, None), "HMPE 80 t + tail": (hm, tail)}


def geometry():
    """Every water level with every ship draft; the barges float at one draft."""
    conditions = {"ship": list(DRAFTS.values()), "barge_fwd": [BARGE_DRAFT_M], "barge_aft": [BARGE_DRAFT_M]}
    return sweep(BODIES, SPECS, list(WATER_LEVELS_M.values()), conditions)


def case_lines(water_level: str, draft: str) -> list[BerthLine]:
    geo = line_geometry(BODIES, SPECS, WATER_LEVELS_M[water_level],
                        {"ship": DRAFTS[draft], "barge_fwd": BARGE_DRAFT_M, "barge_aft": BARGE_DRAFT_M})
    return [BerthLine(g.name, g.chock, g.hook, s.mbl_kn, s.count) for g, s in zip(geo, SPECS)]


def hull_checks():
    """Each line in plan from its chock, plus one alternative lead that bears on the bow shoulder."""
    out = {}
    by_name = {b.name: b for b in BODIES}
    for name, chock, body, fitting, _ in LINES:
        b = by_name[body]
        far = b.place(fitting, 0.0, Condition(BARGE_DRAFT_M) if b.floating else None)
        out[name] = line_hull_contact(OUTLINE, CHOCKS[chock], (float(far[0]), float(far[1])), (0.0, 1.0))
    hook = DOLPHINS.place("hook_aft", 0.0, None)
    out["Forward spring led from the breast chock"] = line_hull_contact(
        OUTLINE, CHOCKS["fwd_breast"], (float(hook[0]), float(hook[1])), (0.0, 1.0))
    return out


def wind_load_kn() -> float:
    return 0.5 * AIR_DENSITY * LATERAL_COEFFICIENT * SIDE_AREA_M2 * WIND_SPEED_M_S**2 / 1000.0


@dataclass(frozen=True)
class CaseResult:
    rope: str
    case: str
    balance: object
    static: object
    checks: tuple
    initial_deflection_m: float
    stiffness: object
    periods: object


def _fender_deflection(reaction_kn: float) -> float:
    pts = FENDER_CURVE
    for (x0, y0), (x1, y1) in zip(pts, pts[1:]):
        if reaction_kn <= y1:
            return x0 + (x1 - x0) * (reaction_kn - y0) / (y1 - y0)
    raise ValueError("pretension pull beyond the fender curve")


@dataclass(frozen=True)
class CaseModel:
    """Lines, balanced pretension and fenders of one rope and case, before any external load."""

    lines: tuple
    balance: object
    initial_deflection_m: float
    solver_lines: tuple
    solver_fenders: tuple
    stiff_lines: tuple
    stiff_fenders: tuple


def build_case(rope_name: str, water_level: str, draft: str) -> CaseModel:
    rope, tail = ropes()[rope_name]
    lines = case_lines(water_level, draft)
    balance = balance_pretension(lines, minimum_percent=PRETENSION_RANGE_PERCENT[0],
                                 maximum_percent=PRETENSION_RANGE_PERCENT[1],
                                 target_percent=PRETENSION_TARGET_PERCENT, fender_centre=(0.0, SIDE_Y_M))
    # Each fender carries half the pull toward the berth at the design position.
    initial = _fender_deflection(balance.load.toward_berth_kn / len(FENDER_X_M))
    fenders = tuple(SolverFender(f"Fender x={x:+.0f}", x, FENDER_CURVE, initial) for x in FENDER_X_M)
    solver_lines, stiff_lines = [], []
    for ln in lines:
        length = math.dist(ln.fairlead, ln.receiver)
        tail_len = TAIL_LENGTH_M if tail else 0.0
        t0 = balance.tension_kn[ln.name]
        # Lengths are fairlead to bitt at the pretension, so the tangent stiffness is EA / L0 (as in the solver).
        k = line_stiffness(rope, length - tail_len, tail, tail_len, pretension_kn=t0)
        solver_lines.append(SolverLine(ln.name, ln.fairlead, ln.receiver, LoadStrain.linear(k.equivalent_ea_kn), t0,
                                       ln.mbl_kn, ln.count))
        stiff_lines.append(StiffLine(ln.name, ln.fairlead, ln.receiver, k.k_kn_per_m, t0, ln.count))
    k_fender = FENDER_CURVE[1][1] / FENDER_CURVE[1][0]  # first slope of the curve, valid while below 0.25 m
    stiff_fenders = tuple(Fender(x, k_fender, initial) for x in FENDER_X_M)
    return CaseModel(tuple(lines), balance, initial, tuple(solver_lines), fenders, tuple(stiff_lines), stiff_fenders)


def run_case(rope_name: str, water_level: str, draft: str) -> CaseResult:
    m = build_case(rope_name, water_level, draft)
    load = ExternalLoad(ALONG_BERTH_KN, -wind_load_kn(), 0.0)
    static = solve_berth(m.solver_lines, m.solver_fenders, load, ship_side_y_m=SIDE_Y_M, reference=(0.0, 0.0),
                         load_steps=20)
    checks = tuple(check_lines(m.lines, static.line_tension_kn, LIMITS))
    stiff = berth_stiffness(m.stiff_lines, m.stiff_fenders, ship_side_y_m=SIDE_Y_M)
    mass = ShipMass(DISPLACEMENT_T, ADDED["surge"] * DISPLACEMENT_T, ADDED["sway"] * DISPLACEMENT_T,
                    DISPLACEMENT_T * GYRADIUS_M**2, ADDED["yaw"] * DISPLACEMENT_T * GYRADIUS_M**2)
    return CaseResult(rope_name, f"{draft}, {water_level}", m.balance, static, checks, m.initial_deflection_m, stiff,
                      natural_periods(stiff, mass))


def spud_check(result: CaseResult, barge: str, water_level: str):
    """Horizontal pull of the ship's lines on one barge, shared equally by its spuds."""
    names = [n for n, _, b, _, _ in LINES if b == barge]
    counts = {n: k for n, _, _, _, k in LINES}
    fx = sum(counts[n] * result.static.berth_load_on_bitts_kn[n][0] for n in names)
    fy = sum(counts[n] * result.static.berth_load_on_bitts_kn[n][1] for n in names)
    per_spud = math.hypot(fx, fy) / SPUDS_PER_BARGE
    length = free_length_m(guide_height_above_keel_m=SPUD_GUIDE_ABOVE_KEEL_M, draft_m=BARGE_DRAFT_M,
                           water_level_m=WATER_LEVELS_M[water_level], mudline_m=MUDLINE_M, fixity_depth=SPUD_FIXITY)
    r = spud_response(SPUD_TUBE, length, youngs_modulus=SPUD_MODULUS, clearance=SPUD_CLEARANCE)
    return {"barge": barge, "load_kn": per_spud, "free_length_m": length, "stiffness_kn_per_m": r.stiffness_kn_per_m,
            "deflection_m": r.deflection_m(per_spud), "moment_knm": r.moment_knm(per_spud),
            "stress_mpa": r.stress_kpa(per_spud) / 1000.0}


DESIGN_CASES = (("ballast", "MHWS"), ("laden", "LAT"))


def compute() -> dict:
    sw = geometry()
    cases = [run_case(rope, wl, dr) for rope in ropes() for dr, wl in DESIGN_CASES]
    spuds = [spud_check(c, b, c.case.split(", ")[1]) for c in cases for b in ("barge_fwd", "barge_aft")]
    governing = max(sw.governing.values(), key=lambda g: abs(g.vertical_angle_deg))
    chock_z = governing.chock[2]
    lead = LeadGeometry(freeboard_m=chock_z - 0.7 - governing.water_level_m, lead_above_deck_m=0.7,
                        shore_above_water_m=governing.hook[2] - governing.water_level_m,
                        horizontal_m=math.hypot(governing.hook[0] - governing.chock[0],
                                                governing.hook[1] - governing.chock[1]))
    return {
        "ship_design_mbl_kn": ship_design_mbl(SIDE_AREA_M2),
        "lines_required": head_stern_breast_lines(SIDE_AREA_M2, bulk_or_tanker=True),
        "ropes": ropes(),
        "sweep": sw,
        "hull": hull_checks(),
        "cases": cases,
        "spuds": spuds,
        "wind_kn": wind_load_kn(),
        "governing_angle": governing,
        "lead": lead,
        "roller": LeadGeometry(lead.freeboard_m, 0.4, lead.shore_above_water_m, lead.horizontal_m),
    }


# ------------------------------------------------------------------ report


def _e(v) -> str:
    return escape(str(v), quote=True)


def _f(v: float, d: int = 1) -> str:
    return f"{v:.{d}f}"


def highest_line_utilisation(res: dict):
    """(case, line check) with the highest line utilisation over every rope and design case."""
    return max(((c, k) for c in res["cases"] for k in c.checks), key=lambda ck: ck[1].line_utilisation)


def _worst(c: CaseResult):
    worst = max(c.checks, key=lambda k: k.line_utilisation)
    angle = max(c.checks, key=lambda k: abs(k.vertical_angle_deg))
    return worst, angle


def render(res: dict) -> str:
    cases = res["cases"]
    fails = [(c, k) for c in cases for k in c.checks if not k.passes]
    decision = ("Every line passes the OCIMF MEG4 (2018) example limits (50 % of ship design MBL, brake at 60 % of ship "
                "design MBL, 25 degree vertical angle) in both ropes and both design cases."
                if not fails else
                f"Failed OCIMF MEG4 (2018) line checks ({len(fails)}) include "
                + "; ".join(f"{k.name} ({c.rope}, {c.case}, {k.governing})" for c, k in fails) + ".")
    top_case, top = highest_line_utilisation(res)
    rows = []
    for c in cases:
        worst, angle = _worst(c)
        brake = max(k.brake_utilisation for k in c.checks)
        rows.append((c.rope, c.case, f"{worst.name}: {worst.line_utilisation:.3f}", f"{brake:.3f}",
                     f"{angle.name}: {abs(angle.vertical_angle_deg):.1f}",
                     f"{c.static.sway_m:+.2f} / {c.static.surge_m:+.2f}",
                     _f(min(c.static.fender_reaction_kn.values()), 0),
                     "pass" if all(k.passes for k in c.checks) else "FAIL"))
    contact = [n for n, h in res["hull"].items() if h.contact]
    mbl = res["ship_design_mbl_kn"]
    pp, _ = res["ropes"]["PP/PET 80 t"]
    hm, tail = res["ropes"]["HMPE 80 t + tail"]
    front = [
        '<section class="summary"><h1>Berth mooring calculation: worked example</h1>',
        f'<p>Generic Supramax-size bulk carrier, about {DEADWEIGHT_T:,.0f} t deadweight, port side to two breasting '
        'dolphins, head, breast and stern lines to two spudded barges. Every input is generic; see the appendix.</p>',
        f'<h2>Decision</h2><p><b>{_e(decision)}</b></p>',
        f'<p class="highest">Highest line utilisation of all cases: {top.line_utilisation:.3f} ({_e(top.name)}, '
        f'{_e(top_case.rope)}, {_e(top_case.case)}) against 50 % of ship design MBL.</p>',
        f'<p>Lines: {sum(k for *_, k in LINES)} lines of {LINE_MBL_T:.0f} t ({LINE_MBL_KN:.1f} kN) MBL. Ship design '
        f'MBL {mbl:.1f} kN (IMO MSC.1/Circ.1175/Rev.2, appendix A, 3.2.1, side area {SIDE_AREA_M2:.0f} m2, '
        f'ILLUSTRATIVE). Ropes from rope.csv: {_e(pp.label)} ({pp.mbl_kn:.1f} kN) and {_e(hm.label)} '
        f'({hm.mbl_kn:.1f} kN) with an {TAIL_LENGTH_M:.0f} m {_e(tail.label)} tail. The IMO rule for a bulk carrier '
        f'(appendix A, 3.3.2) gives {res["lines_required"]:.3f} head, stern and breast lines; 3.3.3 rounds that '
        f'to {round(res["lines_required"])} required lines. The plan has '
        f'{sum(k for n, *_, k in LINES if "spring" not in n)} plus {sum(k for n, *_, k in LINES if "spring" in n)} '
        'springs.</p>',
        f'<p>Load: {res["wind_kn"]:.0f} kN off the berth (60 kn beam wind, coefficient {LATERAL_COEFFICIENT}, '
        f'ILLUSTRATIVE) and {ALONG_BERTH_KN:.0f} kN along it. Pretension balanced inside '
        f'{PRETENSION_RANGE_PERCENT[0]:g} to {PRETENSION_RANGE_PERCENT[1]:g} % of MBL (PIANC MarCom WG 153B (2022), '
        f'p. 7-166, assumed), target {PRETENSION_TARGET_PERCENT} %.</p>',
        _table(("Rope", "Case", "Highest line util. (tension / 0.50 MBL)", "Highest brake util.",
                "Steepest line (deg)", "Sway / surge (m)", "Lowest fender reaction (kN)", "Status"), rows),
        '<p>Table 1. Static balance under the steady load. Utilisation is demand over limit; 1.000 is at the '
        'limit. Negative sway is away from the berth; a zero fender reaction means the ship is off that fender.</p>',
        f'<p>Hull contact: {_e(", ".join(contact) if contact else "none of the lines touches the hull")}. '
        f'Steepest line over all tides and drafts: {_e(res["governing_angle"].name)}, '
        f'{abs(res["governing_angle"].vertical_angle_deg):.1f} deg.</p>',
        '<p>This is a screening static analysis. Line weight, sag, dynamics, passing ships and barge movement are '
        'not modelled. The MEG4 limits are paraphrased examples held in berth_limits; check the book first.</p>',
        '<div class="signoff"><h2>Sign-off</h2>',
        _table(("Prepared", "Checked", "Approved", "Date"), [("", "", "", "")]),
        '</div></section>',
    ]
    app = ['<section class="appendix"><h1>Appendix: full working</h1>', '<h2>A1. Inputs</h2>']
    app.append(_table(("Line", "Chock (x, y, z above keel)", "To", "Number"),
                      [(n, f"{CHOCKS[c][0]:g}, {CHOCKS[c][1]:g}, {CHOCK_Z_M:g}", f"{b}.{f}", k)
                       for n, c, b, f, k in LINES]))
    app.append('<p>Table A1. Line plan. Ship drafts (midship, trim by stern): '
               + "; ".join(f"{k} {v.draft_m:g} m, {v.trim_deg:g} deg" for k, v in DRAFTS.items())
               + ". Water levels above chart datum: " + "; ".join(f"{k} {v:g} m" for k, v in WATER_LEVELS_M.items())
               + f". Barge draft {BARGE_DRAFT_M:g} m. Dolphin hooks 5.5 m above datum.</p>")
    app.append('<h2>A2. Line geometry at every tide and draft</h2>')
    sw = res["sweep"]
    app.append(_table(("Line", "Length range (m)", "Steepest case", "Vertical angle (deg)", "Plan angle (deg)"),
                      [(n, f"{lo:.2f} to {hi:.2f}",
                        f"{_draft_name(g.conditions['ship'])}, water {g.water_level_m:g} m",
                        _f(g.vertical_angle_deg, 2), _f(g.plan_angle_deg, 1))
                       for n, g in sw.governing.items() for lo, hi in [sw.length_range_m[n]]]))
    app.append('<p>Table A2. berth_geometry.sweep over 3 water levels x 2 drafts. Lines to the floating barges change '
               'with the ship draft only; lines to the dolphins change with tide too. A tie between cases goes to the '
               'first case.</p>')
    app.append('<h2>A3. Line against the hull</h2>')
    app.append(_table(("Line", "Contact", "Inside hull (m)", "Clearance (m)", "Lead from chock (deg)"),
                      [(n, "yes" if h.contact else "no", _f(h.inside_length_m, 2),
                        "n/a" if h.clearance_m is None else _f(h.clearance_m, 2), _f(h.lead_from_chock_deg, 1))
                       for n, h in res["hull"].items()]))
    app.append('<p>Table A3. hull_contact.line_hull_contact on the deck-edge outline. The last row shows why the '
               'forward spring is led from the parallel body: from the breast chock it would bear on the bow '
               'shoulder.</p>')
    app.append('<h2>A4. Where the steepest line leaves the ship</h2>')
    lead, roller = res["lead"], res["roller"]
    app.append(chock_schematic_svg(lead, roller, title=f"{res['governing_angle'].name}: where the line leaves the ship"))
    app.append(f'<p>Figure A1. chock_schematic for the steepest line: from the closed chock, drop {lead.drop_m:.2f} m '
               f'over plan length {lead.horizontal_m:.2f} m gives {lead.vertical_angle_deg:.2f} deg, as table A2. The '
               f'right panel is the same line from a roller fairlead 0.4 m above deck, for comparison: '
               f'{roller.vertical_angle_deg:.2f} deg. Freeboard is taken at the chock, trim included.</p>')
    for c in cases:
        app.append(f'<h2>A5. {_e(c.rope)}, {_e(c.case)}</h2>')
        app.append(_table(("Line", "Pretension (% MBL)", "Pretension (kN)", "Tension (kN)", "Line util.",
                           "Brake util.", "Angle (deg)", "Governing", "Status"),
                          [(k.name, _f(c.balance.percent_mbl[k.name], 2), _f(c.balance.tension_kn[k.name]),
                            _f(k.tension_kn), _f(k.line_utilisation, 3), _f(k.brake_utilisation, 3),
                            _f(k.vertical_angle_deg, 2), k.governing, k.status) for k in c.checks]))
        s = c.static
        app.append(f'<p>Table. Pretension pull toward the berth {c.balance.load.toward_berth_kn:.1f} kN, carried by '
                   f'the fenders at {c.initial_deflection_m:.3f} m initial deflection each. Offset: surge '
                   f'{s.surge_m:+.3f} m, sway {s.sway_m:+.3f} m, yaw {s.yaw_deg:+.3f} deg. Fender reactions: '
                   + ", ".join(f"{k} {v:.0f} kN" for k, v in s.fender_reaction_kn.items())
                   + f'. Total load on the berth: {s.berth_load_total_kn[0]:.0f} kN along, '
                   f'{s.berth_load_total_kn[1]:.0f} kN across. Stiffness about the design position: surge '
                   f'{c.stiffness.surge:.0f} kN/m, sway {c.stiffness.sway:.0f} kN/m, yaw '
                   f'{c.stiffness.yaw / 1000:.0f} MN m/rad; natural periods (diagonal) surge {c.periods.surge_s:.1f} s, '
                   f'sway {c.periods.sway_s:.1f} s, yaw {c.periods.yaw_s:.1f} s.</p>')
    app.append('<h2>A6. Spuds</h2>')
    app.append(_table(("Rope, case", "Barge", "Load per spud (kN)", "Free length (m)", "k (kN/m)",
                       "Guide movement (m)", "Moment at fixity (kN m)", "Bending stress (MPa)"),
                      [(f"{c.rope}, {c.case}", s["barge"], _f(s["load_kn"]), _f(s["free_length_m"], 2),
                        _f(s["stiffness_kn_per_m"], 0), _f(s["deflection_m"], 3), _f(s["moment_knm"], 0),
                        _f(s["stress_mpa"], 0))
                       for c, pair in zip(cases, zip(res["spuds"][::2], res["spuds"][1::2])) for s in pair]))
    app.append(f'<p>Table A6. spud_pile, {SPUD_TUBE.outside_diameter_m:g} m x {SPUD_TUBE.wall_thickness_m * 1000:.3f} '
               f'mm tube, {SPUDS_PER_BARGE} spuds per barge sharing the load equally. Fixity depth, modulus and '
               'clearance are illustrative. No allowable stress is applied: the acceptance of the spud stress is '
               'not established. The barge movement is not fed back into the line lengths.</p>')
    app.append('<h2>A7. Sources</h2><p>' + "; ".join(_e(f"{k}: {v.source}") for k, v in
               (("line", LIMITS.line_fraction_of_mbl), ("brake", LIMITS.brake_fraction_of_ship_mbl),
                ("ship design MBL", LIMITS.ship_design_mbl_kn), ("angle", LIMITS.vertical_angle_deg))) + '.</p>')
    app.append(f'<p>Ropes: {_e(pp.ea_note)} ({_e(pp.label)}); {_e(hm.ea_note)} ({_e(hm.label)}); '
               f'{_e(tail.ea_note)} ({_e(tail.label)}). Regenerate: python examples/mooring/berth_worked_example.py '
               '--write.</p></section>')
    return ReportRenderer().render_html(front + app, title="Berth mooring worked example", css=_CSS)


def _draft_name(cond: Condition) -> str:
    return next(k for k, v in DRAFTS.items() if v == cond)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--write", action="store_true", help=f"write {REPORT.name}")
    args = parser.parse_args()
    res = compute()
    print(f"ship design MBL {res['ship_design_mbl_kn']:.1f} kN; wind {res['wind_kn']:.1f} kN")
    for c in res["cases"]:
        worst, angle = _worst(c)
        print(f"{c.rope} | {c.case} | pull {c.balance.load.toward_berth_kn:.1f} kN | worst {worst.name} "
              f"{worst.tension_kn:.1f} kN util {worst.line_utilisation:.3f} | steepest {angle.name} "
              f"{angle.vertical_angle_deg:.2f} | sway {c.static.sway_m:+.3f} surge {c.static.surge_m:+.3f} "
              f"yaw {c.static.yaw_deg:+.3f} | pass {all(k.passes for k in c.checks)}")
    for s in res["spuds"]:
        print(s)
    for n, h in res["hull"].items():
        print(n, h.contact, round(h.inside_length_m, 2), h.clearance_m)
    if args.write:
        REPORT.write_text(render(res), encoding="utf-8", newline="\n")
        print(f"wrote {REPORT}")


if __name__ == "__main__":
    main()
