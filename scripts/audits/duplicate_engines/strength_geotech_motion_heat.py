"""Duplicate-engine audit, second part (PRO-119): six more groups.

Groups: weld and bolt strength, padeye, tubular joint, soil resistance,
vessel motion and heat transfer. Each group runs its members on the same 50
deterministic cases (fixed seed, offshore ranges), adapted to a common
signature, and writes one CSV row per member and case to
``docs/audits/duplicate-engines-2026-12-20/strength_geotech_motion_heat.csv``,
then splits it into one file per group (``_split.py``).

``rel_diff`` is ``(value - reference) / |reference|``. The reference is the
named ``reference_member`` evaluated at the same inputs, including any constant
the member fixes internally (gravity, density, a rounded factor); a constant
difference is reported separately as its own formula row (``*_own_constant``
or ``*_vs_exact``). Members that round their output carry the half-unit of
that rounding as a bound; iterative members carry their stated convergence
tolerance. Where a group has a single implementation of a quantity, the
reference is an independent closed-form hand value written in this script
(``hand: ...``); that is a representation check, not a second implementation.

Members are compared only with members that claim the same formula, standard
and edition. Differences between standards, editions or stated variants are
written as their own formula rows (``*_variant``) and summarised in the audit
note.

Run: ``uv run python scripts/audits/duplicate_engines/strength_geotech_motion_heat.py``.
"""

from __future__ import annotations

import csv
import math
import os
import random
import warnings
from collections import defaultdict
from dataclasses import dataclass
from pathlib import Path
from typing import Callable

warnings.simplefilter("ignore")

ROOT = Path(__file__).resolve().parents[3]
OUT = (
    ROOT
    / "docs"
    / "audits"
    / "duplicate-engines-2026-12-20"
    / "strength_geotech_motion_heat.csv"
)
N_CASES = 50
SEED = 20261221
G0 = 9.80665
IN = 0.0254  # m per inch (exact)
LBF = 4.4482216152605  # N per lbf (NIST SP 811)
PSI = LBF / IN**2  # Pa per psi

# flange_analysis resolves its clause citations against a wiki; the tracked
# metadata-only stubs under the repository root serve (as in its tests).
os.environ.setdefault("LLM_WIKI_PATH", str(ROOT))


@dataclass
class Member:
    """One implementation adapted to the common signature of a formula."""

    name: str
    fn: Callable[[dict], float]
    ref: Callable[[dict], float] | None = None  # reference at the member's constants
    bound: Callable[[dict, float], float] | None = None  # allowed |abs diff|
    note: str = ""


ROWS: list[dict] = []
SUMMARY: dict = {}


def run(
    group: str, formula: str, cases: list[dict], members: list[Member], ref_name: str
) -> None:
    """Evaluate members on every case and record CSV rows and pair maxima."""
    ref_member = next(m for m in members if m.name == ref_name)
    for m in members:
        worst = (0.0, None, 0.0)
        failures = 0
        for i, case in enumerate(cases):
            ref_fn = m.ref or ref_member.fn
            try:
                ref = ref_fn(case)
                value = m.fn(case)
            except Exception as exc:  # refused: recorded, not hidden
                failures += 1
                ROWS.append(
                    dict(
                        group=group,
                        formula=formula,
                        member=m.name,
                        case=i,
                        value=f"ERROR {type(exc).__name__}: {exc}"[:200],
                        reference_member=ref_name,
                        rel_diff="",
                    )
                )
                continue
            rel = (
                (value - ref) / abs(ref)
                if ref != 0
                else (0.0 if value == 0 else math.inf)
            )
            bound = m.bound(case, ref) / abs(ref) if (m.bound and ref) else 0.0
            ROWS.append(
                dict(
                    group=group,
                    formula=formula,
                    member=m.name,
                    case=i,
                    value=repr(float(value)),
                    reference_member=ref_name,
                    rel_diff=f"{rel:.3e}",
                )
            )
            if abs(rel) >= abs(worst[0]):
                worst = (rel, i, bound)
        SUMMARY[(group, formula, m.name)] = (ref_name, worst, failures, m.note)


def rng_cases(seed: int, maker: Callable[[random.Random], dict]) -> list[dict]:
    r = random.Random(seed)
    return [maker(r) for _ in range(N_CASES)]


def loguniform(r: random.Random, lo: float, hi: float) -> float:
    return math.exp(r.uniform(math.log(lo), math.log(hi)))


def half(dp: int) -> Callable[[dict, float], float]:
    return lambda c, v: 0.5 * 10.0 ** (-dp)


# ======================================================= 1. weld and bolt
def group_weld_bolt() -> None:
    from digitalmodel.lifting_lug import welded_study as ws
    from digitalmodel.lifting_lug.assessment import (
        DirectWeld,
        PadeyeAllowables,
        PlateGeometry,
        SlingLoad,
        assess_padeye,
    )
    from digitalmodel.process_piping.bolting import BoltUp, check_bolt_up
    from digitalmodel.structural.flange_analysis.calculations import analyze
    from digitalmodel.structural.parachute import deployment_checks as dc
    from digitalmodel.structural.parachute.member_check import (
        bolt_shear_check,
        pin_shear_check,
        weld_throat_check,
    )

    group = "weld_bolt"

    # ---- direct shear on an effective weld throat, tau = P / (L a)
    def wmaker(r):
        b = r.uniform(80.0, 400.0)
        return dict(
            P=loguniform(r, 5.0, 2000.0),  # force (kN for SI members)
            B=b,  # weld line length, two lines give L = 2B (mm)
            leg=r.uniform(4.0, 16.0),  # fillet leg (mm)
            t=r.uniform(10.0, 60.0),
        )

    wc = rng_cases(SEED + 1, wmaker)

    def throat(c):
        return c["leg"] / math.sqrt(2.0)

    def tau_ref(c):  # hand: P / (L a), N/mm2
        return c["P"] * 1000.0 / (2.0 * c["B"] * throat(c))

    def parachute_weld(c):
        return weld_throat_check(c["P"] * 1000.0, 2.0 * c["B"], throat(c), 1.0)[
            "demand_psi"
        ]

    def padeye_weld(c):
        plate = PlateGeometry(c["t"], 50.0, 52.0, 200.0, 150.0)
        load = SlingLoad(c["P"], 1.0, 1.0, "audit case")
        weld = DirectWeld(2.0 * c["B"], throat(c))
        out = assess_padeye(plate, load, PadeyeAllowables(), weld)
        return next(x for x in out.checks if x.name == "weld_direct_shear").demand_mpa

    def welded_study_throat(c):
        # Hole on the base centroid line (rx = 0) and vertical load: no moment.
        geom = ws.Geometry(
            width=c["B"],
            height=2.0 * c["B"],
            hole_x=0.0,
            hole_y=c["B"],
            hole_radius=0.1 * c["B"],
            weld_leg=c["leg"],
            source="audit case",
        )
        load = ws.Load(gross_kip=c["P"] * 1000.0, factor=1.0, lug_count=1, source="audit")
        return ws.demands(geom, load, c["t"], 1.0, 1.0, 0.0, 1)["throat_ksi"]

    wname = "hand: P / (L a)"
    run(
        group,
        "weld_direct_shear_throat_stress",
        wc,
        [
            Member(wname, tau_ref),
            Member(
                "structural/parachute/member_check.py:weld_throat_check",
                parachute_weld,
                note="lbf/in/psi; numerically homogeneous",
            ),
            Member(
                "lifting_lug/assessment.py:assess_padeye(weld_direct_shear)",
                padeye_weld,
            ),
            Member(
                "lifting_lug/welded_study.py:demands(throat_ksi), zero moment",
                welded_study_throat,
                note="kip/in/ksi; numerically homogeneous; throat = leg/sqrt(2)",
            ),
        ],
        wname,
    )

    # ---- fillet throat from leg: a = leg / sqrt(2)
    tname = "lifting_lug/welded_study.py:demands throat = leg/sqrt(2)"

    def ws_throat(c):  # recover a from the member: a = P / (L tau)
        return c["P"] * 1000.0 / (2.0 * c["B"] * welded_study_throat(c))

    def parachute_hw(c):  # the Hardware default is 0.707 x 0.120 in
        return dc.Hardware().weld_throat_in / 0.120 * c["leg"]

    run(
        group,
        "fillet_throat_from_leg_own_constant",
        wc,
        [
            Member(tname, ws_throat, ref=throat),
            Member(
                "structural/parachute/deployment_checks.py:Hardware.weld_throat_in default",
                parachute_hw,
                ref=throat,
                note="0.707 x leg, 1/sqrt(2) rounded to 3 decimals",
            ),
        ],
        tname,
    )

    # ---- bolt / pin shear, tau = V / (n pi d^2 / 4)
    def bmaker(r):
        return dict(
            V=loguniform(r, 1.0e3, 5.0e5),
            d=r.uniform(0.25, 2.0),
            n=r.randint(1, 12),
        )

    bc = rng_cases(SEED + 2, bmaker)

    def shear_ref(c):
        return c["V"] / (c["n"] * math.pi * c["d"] ** 2 / 4.0)

    def clevis_shear(c):  # two planes; force chosen so that n planes = 2 n/2
        spec = dc.Hardware(
            pin_diameter_in=c["d"],
            bolt_diameter_in=c["d"],
            bolt_area_in2=0.5 * math.pi * c["d"] ** 2 / 4,
        )
        return dc.clevis(c["V"] * 2.0 / c["n"], spec)["pin_shear"]["demand_psi"]

    sname = "hand: V / (n pi d^2 / 4)"
    run(
        group,
        "bolt_pin_shear_stress",
        bc,
        [
            Member(sname, shear_ref),
            Member(
                "structural/parachute/member_check.py:bolt_shear_check",
                lambda c: bolt_shear_check(c["V"], c["d"], c["n"], 1.0)["demand_psi"],
            ),
            Member(
                "structural/parachute/member_check.py:pin_shear_check",
                lambda c: pin_shear_check(c["V"] / c["n"], c["d"], 1, 1.0)["demand_psi"],
            ),
            Member(
                "structural/parachute/deployment_checks.py:clevis(pin_shear)",
                clevis_shear,
            ),
        ],
        sname,
    )

    # ---- gasket design loads, ASME VIII-1 App. 2, 2-5(c)
    def gmaker(r):
        od = r.uniform(16.6, 19.0)
        return dict(
            b0=r.uniform(0.08, min(0.6, (od - 16.25) / 2.0)),
            od=od,
            m=r.uniform(0.5, 3.75),
            y=r.uniform(0.0, 26000.0),
            P=r.uniform(0.0, 3000.0),
        )

    gc = rng_cases(SEED + 3, gmaker)

    def flange_case(c):
        return {
            "flange_type": "integral",
            "units": "US_customary",
            "geometry": {"A": 22.0, "B": 16.0, "C": 20.25, "t": 1.75,
                         "g0": 0.75, "g1": 0.75, "h": 0.375},
            "bolts": {"count": 16, "diameter": 1.0, "root_area": 0.566,
                      "Sa": 20000.0, "Sb": 20000.0},
            "gasket": {"m": c["m"], "y": c["y"], "b0": c["b0"],
                       "outer_diameter": c["od"], "inner_diameter": 16.25},
            "design": {"P": c["P"], "temperature_F": None,
                       "Sf_operating": 20000.0, "Sf_seating": 20000.0,
                       "Sn_operating": 20000.0, "Sn_seating": 20000.0,
                       "hub_stress_multiplier": 1.5,
                       "E_operating": 27.9e6, "E_seating": 27.9e6},
        }

    def bG(c):  # App. 2-5(c) effective width and reaction diameter
        b = c["b0"] if c["b0"] <= 0.25 else 0.5 * math.sqrt(c["b0"])
        g = (c["od"] + 16.25) / 2 if c["b0"] <= 0.25 else c["od"] - 2 * b
        return b, g

    def flange(c, key):
        return analyze(flange_case(c))["bolt_loads"][key]

    def bolting(c, key):
        b, g = bG(c)
        joint = BoltUp(
            facing="rf_spiral_wound",
            bolt_count=16,
            bolt_area_m2=0.566 * IN**2,
            bolt_diameter_m=1.0 * IN,
            target_bolt_stress_pa=40000.0 * PSI,
            maximum_bolt_stress_pa=60000.0 * PSI,
            minimum_bolt_stress_pa=20000.0 * PSI,
            nut_factor=0.2,
            gasket_contact_area_m2=math.pi / 4 * (c["od"] ** 2 - 16.25**2) * IN**2,
            gasket_seating_min_pa=1.0,
            gasket_operating_min_pa=1.0,
            gasket_max_pa=1.0e12,
            retained_load_fraction=0.8,
            flange_load_limit_n=1.0e12,
            pressure_pa=c["P"] * PSI,
            gasket_inside_diameter_m=16.25 * IN * 0.999,
            effective_gasket_width_m=b * IN,
            gasket_reaction_diameter_m=g * IN,
            gasket_m=c["m"],
            gasket_y_pa=max(c["y"], 1e-9) * PSI,
        )
        res = check_bolt_up(joint)
        return (res.seating_design_load_n if key == "Wm2" else res.operating_design_load_n) / LBF

    def wm2_hand(c, pi=math.pi):
        b, g = bG(c)
        return pi * b * g * c["y"]

    def wm1_hand(c, quarter_pi=math.pi / 4, pi=math.pi):
        b, g = bG(c)
        return quarter_pi * g**2 * c["P"] + 2 * b * pi * g * c["m"] * c["P"]

    bname = "process_piping/bolting.py:check_bolt_up (pi; ASME VIII-1-2023 App. 2)"
    fname = "structural/flange_analysis/calculations.py:analyze (0.785, 3.14; ASME VIII-1 2019 App. 2)"
    gc2 = [c for c in gc if c["y"] > 0.0]
    run(
        group,
        "gasket_seating_Wm2_variant",
        gc2,
        [
            Member(bname, lambda c: bolting(c, "Wm2")),
            Member(fname, lambda c: flange(c, "Wm2"), note="3.14 for pi"),
        ],
        bname,
    )
    run(
        group,
        "gasket_seating_Wm2_own_constant",
        gc2,
        [
            Member(bname, lambda c: bolting(c, "Wm2"), ref=wm2_hand),
            Member(fname, lambda c: flange(c, "Wm2"), ref=lambda c: wm2_hand(c, 3.14)),
        ],
        bname,
    )
    gc3 = [c for c in gc if c["P"] > 0.0]
    run(
        group,
        "gasket_operating_Wm1_variant",
        gc3,
        [
            Member(bname, lambda c: bolting(c, "Wm1")),
            Member(fname, lambda c: flange(c, "Wm1"), note="0.785 for pi/4, 3.14 for pi"),
        ],
        bname,
    )
    run(
        group,
        "gasket_operating_Wm1_own_constant",
        gc3,
        [
            Member(bname, lambda c: bolting(c, "Wm1"), ref=wm1_hand),
            Member(
                fname,
                lambda c: flange(c, "Wm1"),
                ref=lambda c: wm1_hand(c, 0.785, 3.14),
            ),
        ],
        bname,
    )

    # ---- bolt assembly load and torque (PCC-1-2019 sec. 12): single member
    def tmaker(r):
        return dict(n=r.choice((4, 8, 12, 16, 24)), d=r.uniform(0.012, 0.064),
                    S=r.uniform(150e6, 500e6), K=r.uniform(0.12, 0.22))

    tc = rng_cases(SEED + 4, tmaker)

    def pcc1(c, key):
        a = 0.75 * math.pi * c["d"] ** 2 / 4
        joint = BoltUp(
            facing="rtj", bolt_count=c["n"], bolt_area_m2=a, bolt_diameter_m=c["d"],
            target_bolt_stress_pa=c["S"], maximum_bolt_stress_pa=2 * c["S"],
            minimum_bolt_stress_pa=0.5 * c["S"], nut_factor=c["K"],
            gasket_contact_area_m2=0.01, gasket_seating_min_pa=1.0,
            gasket_operating_min_pa=1.0, gasket_max_pa=1e15, retained_load_fraction=1.0,
            flange_load_limit_n=1e15, pressure_pa=0.0, gasket_inside_diameter_m=0.1,
            effective_gasket_width_m=0.005, gasket_reaction_diameter_m=0.12,
            gasket_m=3.0, gasket_y_pa=1e6,
        )
        res = check_bolt_up(joint)
        return res.assembly_load_n if key == "F" else res.torque_per_bolt_nm

    def f_hand(c):
        return c["n"] * 0.75 * math.pi * c["d"] ** 2 / 4 * c["S"]

    run(
        group,
        "bolt_assembly_load_F_nAS",
        tc,
        [Member("hand: n A S", f_hand),
         Member("process_piping/bolting.py:check_bolt_up(assembly_load_n)",
                lambda c: pcc1(c, "F"))],
        "hand: n A S",
    )
    run(
        group,
        "bolt_torque_KFd",
        tc,
        [Member("hand: K (F/n) d", lambda c: c["K"] * f_hand(c) / c["n"] * c["d"]),
         Member("process_piping/bolting.py:check_bolt_up(torque_per_bolt_nm)",
                lambda c: pcc1(c, "T"))],
        "hand: K (F/n) d",
    )


# =============================================================== 2. padeye
def group_padeye() -> None:
    from digitalmodel.lifting_lug.assessment import PlateGeometry
    from digitalmodel.lifting_lug.code_checks import (
        N001_BETA,
        Padeye,
        dnv_273_checks,
        n001_checks,
    )
    from digitalmodel.lifting_lug.mechanics import plate_demands_mpa
    from digitalmodel.lifting_lug.workflow import lug_checks
    from digitalmodel.structural.parachute import deployment_checks as dc

    group = "padeye"

    def maker(r):
        hole = r.uniform(30.0, 150.0)
        pin = hole * r.uniform(0.80, 0.995)
        return dict(
            P=loguniform(r, 50.0, 5000.0),  # kN
            t=r.uniform(20.0, 100.0),
            pin=pin,
            hole=hole,
            R=hole / 2 * r.uniform(1.6, 3.5),
            fy=r.uniform(235.0, 460.0),
        )

    cases = rng_cases(SEED + 10, maker)

    def mech(c):
        return plate_demands_mpa(c["P"], c["t"], c["pin"], c["hole"], 2 * c["R"], c["R"])

    def lug(c, i):
        return lug_checks(c["P"], c["t"], c["pin"], c["hole"], c["R"], c["fy"])[i].demand_mpa

    def plate(c):
        return PlateGeometry(c["t"], c["pin"], c["hole"], 2 * c["R"], c["R"]).demands(c["P"])

    def spec(c):
        return dc.Hardware(
            pin_diameter_in=c["pin"],
            plate_thickness_in=c["t"],
            bolt_diameter_in=c["pin"],
            bolt_pitch_in=2 * c["pin"],
            bolt_row_spacing_in=2 * c["pin"],
            bolt_area_in2=0.5 * math.pi * c["pin"] ** 2 / 4,
        )

    mname = "lifting_lug/mechanics.py:plate_demands_mpa"
    run(
        group,
        "pin_bearing_nominal_P_over_dt",
        cases,
        [
            Member(mname, lambda c: mech(c).pin_bearing),
            Member("lifting_lug/workflow.py:lug_checks(pin_bearing)", lambda c: lug(c, 0)),
            Member("lifting_lug/assessment.py:PlateGeometry.demands", lambda c: plate(c).pin_bearing),
            Member(
                "structural/parachute/deployment_checks.py:clevis(pin_bearing)",
                lambda c: dc.clevis(c["P"] * 1000.0, spec(c))["pin_bearing"]["demand_psi"],
                note="lbf/in/psi; numerically homogeneous",
            ),
            Member(
                "structural/parachute/deployment_checks.py:bolt_group(plate_bearing)",
                lambda c: dc.bolt_group((6 * c["P"] * 1000.0, 0, 0, 0, 0, 0), spec(c))[
                    "plate_bearing"
                ]["demand_psi"],
                note="six bolts, pure shear; per-bolt bearing",
            ),
        ],
        mname,
    )
    run(
        group,
        "net_tension_P_over_(W-Dh)t",
        cases,
        [
            Member(mname, lambda c: mech(c).net_tension),
            Member("lifting_lug/assessment.py:PlateGeometry.demands", lambda c: plate(c).net_tension),
        ],
        mname,
    )

    def effective_net(c):
        width = min(2 * c["R"] - c["hole"], 8 * c["t"], 1.6 * c["hole"])
        return c["P"] * 1000 / (width * c["t"])

    d3 = "hand: AISC ASD (1989) D3 effective net section"
    run(
        group,
        "net_tension_effective_area_D3",
        cases,
        [Member(d3, effective_net),
         Member("lifting_lug/workflow.py:lug_checks(net_tension)", lambda c: lug(c, 1))],
        d3,
    )

    def pad(c):
        return Padeye(c["t"], c["pin"], c["hole"], c["R"], c["fy"])

    run(
        group,
        "shear_tearout_P_over_2(R-Dh/2)t",
        cases,
        [
            Member(mname, lambda c: mech(c).shear_tearout),
            Member("lifting_lug/workflow.py:lug_checks(shear_tearout)", lambda c: lug(c, 2)),
            Member("lifting_lug/assessment.py:PlateGeometry.demands", lambda c: plate(c).shear_tearout),
            Member(
                "lifting_lug/code_checks.py:n001_checks(shear_tearout) / 1.7",
                lambda c: n001_checks(pad(c), c["P"], "pin_rotates")[1]["demand_mpa"] / 1.7,
            ),
            Member(
                "lifting_lug/code_checks.py:dnv_273_checks(shear_tearout) / 2.0",
                lambda c: dnv_273_checks(pad(c), c["P"])[1]["demand_mpa"] / 2.0,
            ),
        ],
        mname,
    )
    run(
        group,
        "shear_tearout_coefficient_variant",
        cases,
        [
            Member(
                "lifting_lug/code_checks.py:dnv_273_checks (DNV 2.7-3 2011 A.4, 2.0)",
                lambda c: dnv_273_checks(pad(c), c["P"])[1]["demand_mpa"],
            ),
            Member(
                "lifting_lug/code_checks.py:n001_checks (DNVGL-ST-N001 2016 P.2.8, 1.7)",
                lambda c: n001_checks(pad(c), c["P"], "pin_rotates")[1]["demand_mpa"],
            ),
        ],
        "lifting_lug/code_checks.py:dnv_273_checks (DNV 2.7-3 2011 A.4, 2.0)",
    )

    # Contact bearing: loose fit pin/hole < 0.94 uses the same 0.18 sqrt(...)
    # form in both codes; N001 multiplies by beta under the root (P.2.7.4).
    loose = [dict(c, pin=c["hole"] * f) for c, f in zip(cases, [0.5 + 0.0088 * i for i in range(N_CASES)])]
    hname = "hand: 0.18 sqrt(P (1/d - 1/D) E beta / t)"

    def contact(c, beta=1.0):
        return 0.18 * math.sqrt(
            c["P"] * 1000.0 * (1 / c["pin"] - 1 / c["hole"]) * 210_000.0 * beta / c["t"]
        )

    run(
        group,
        "pin_bearing_contact_loose_fit",
        loose,
        [
            Member(hname, contact),
            Member(
                "lifting_lug/code_checks.py:dnv_273_checks(pin_bearing)",
                lambda c: dnv_273_checks(pad(c), c["P"])[0]["demand_mpa"],
            ),
            Member(
                "lifting_lug/code_checks.py:n001_checks(pin_bearing, pin_rotates)",
                lambda c: n001_checks(pad(c), c["P"], "pin_rotates")[0]["demand_mpa"],
            ),
            Member(
                "lifting_lug/code_checks.py:n001_checks(pin_bearing, single_lift)",
                lambda c: n001_checks(pad(c), c["P"], "single_lift")[0]["demand_mpa"],
                ref=lambda c: contact(c, N001_BETA["single_lift"]),
            ),
        ],
        hname,
    )
    run(
        group,
        "pin_bearing_contact_beta_variant",
        loose,
        [
            Member(
                "lifting_lug/code_checks.py:dnv_273_checks(pin_bearing)",
                lambda c: dnv_273_checks(pad(c), c["P"])[0]["demand_mpa"],
            ),
            Member(
                "lifting_lug/code_checks.py:n001_checks(pin_bearing, single_lift)",
                lambda c: n001_checks(pad(c), c["P"], "single_lift")[0]["demand_mpa"],
            ),
        ],
        "lifting_lug/code_checks.py:dnv_273_checks(pin_bearing)",
    )


# ======================================================== 3. tubular joint
def group_tubular_joint() -> None:
    from digitalmodel.fatigue.scf_library import TubularJointGeometry, efthymiou_ty_axial
    from digitalmodel.structural.jacket_topside.joint_checks import (
        ChordLoads,
        JointGeometry,
        JointLoads,
        joint_strength_uc,
    )
    from digitalmodel.structural.structural_analysis.connection_scf import (
        efthymiou_chord_saddle_axial_scf,
    )

    group = "tubular_joint"

    def maker(r):
        D = r.uniform(24.0, 96.0)
        gamma = r.uniform(10.0, 40.0)
        T = D / (2 * gamma)
        return dict(
            D=D,
            T=T,
            d=D * r.uniform(0.25, 0.95),
            t=T * r.uniform(0.3, 1.0),
            theta=r.uniform(30.0, 90.0),
            fy=r.uniform(36.0, 60.0),
            Pc=r.uniform(-0.3, 0.3),  # chord axial / Py, tension positive
        )

    cases = rng_cases(SEED + 20, maker)

    def jsu(c):
        geom = JointGeometry(c["D"], c["T"], [c["theta"]], [c["d"]], [c["t"]])
        inner = c["D"] - 2 * c["T"]
        py = c["fy"] * math.pi / 4 * (c["D"] ** 2 - inner**2)
        return joint_strength_uc(
            geom,
            JointLoads(axial_load=100.0, ipb_moment=0.0, opb_moment=0.0),
            c["fy"],
            ChordLoads(axial_load=c["Pc"] * py / 1.6, ipb_moment=0.0, opb_moment=0.0),
            chord_fu=c["fy"] / 0.8 + 1.0,
        )

    def hand(c, kind):
        beta, gamma = c["d"] / c["D"], c["D"] / (2 * c["T"])
        unit = c["fy"] * c["T"] ** 2 / (1.6 * math.sin(math.radians(c["theta"])))
        lam = c["Pc"]  # FS Pc / Py
        if kind == "axial":
            qu = 2.8 + min(20.0 + 0.8 * gamma, 36.0) * beta**1.6
            qf = max(0.0, 1.0 + 0.3 * lam - 0.8 * lam**2)
            return qu * qf * unit
        qf = max(0.0, 1.0 + 0.2 * lam - 0.4 * lam**2)
        if kind == "ipb":
            return (5.0 + 0.7 * gamma) * beta**1.2 * qf * unit * c["d"]
        return (2.5 + (4.5 + 0.2 * gamma) * beta**2.6) * qf * unit * c["d"]

    for kind, attr in (("axial", "allowable_axial"), ("ipb", "allowable_ipb_moment"),
                       ("opb", "allowable_opb_moment")):
        hname = f"hand: API RP 2A-WSD (2007) Eq. 4.3-1, T/Y, Qu Table 4.3-1, Qf Eq. 4.3-2 ({kind})"
        run(
            group,
            f"joint_strength_{kind}_capacity",
            cases,
            [
                Member(hname, lambda c, k=kind: hand(c, k)),
                Member(
                    "structural/jacket_topside/joint_checks.py:joint_strength_uc",
                    lambda c, a=attr: getattr(jsu(c), a),
                ),
            ],
            hname,
        )

    # ---- Efthymiou T/Y axial chord saddle SCF, DNV-RP-C203 App. B (fixed ends, F1)
    def emaker(r):
        D = r.uniform(500.0, 2000.0)
        gamma = r.uniform(8.0, 32.0)
        T = D / (2 * gamma)
        beta = r.uniform(0.3, 0.75)
        return dict(D=D, T=T, d=beta * D, t=T * r.uniform(0.4, 1.0),
                    theta=r.uniform(40.0, 90.0), alpha=r.uniform(4.0, 30.0))

    ecases = rng_cases(SEED + 21, emaker)

    def saddle_hand(c):
        b, g = c["d"] / c["D"], c["D"] / (2 * c["T"])
        tau, a = c["t"] / c["T"], c["alpha"]
        scf = g * tau**1.1 * (1.11 - 3 * (b - 0.52) ** 2) * math.sin(math.radians(c["theta"])) ** 1.6
        if a < 12.0:
            scf *= 1 - (0.83 * b - 0.56 * b**2 - 0.02) * g**0.23 * math.exp(
                -0.21 * g ** (-1.16) * a**2.5
            )
        return max(scf, 1.0)

    def crown_hand(c):
        b, g = c["d"] / c["D"], c["D"] / (2 * c["T"])
        tau, a = c["t"] / c["T"], c["alpha"]
        return g**0.2 * tau * (2.65 + 5 * (b - 0.65) ** 2) + tau * b * (0.25 * a - 3) * math.sin(
            math.radians(c["theta"])
        )

    def lib(c):
        geom = TubularJointGeometry(D=c["D"], T=c["T"], d=c["d"], t=c["t"],
                                    theta=c["theta"], L=c["alpha"] * c["D"] / 2)
        return efthymiou_ty_axial(geom).scf_chord

    sname = "hand: Efthymiou chord saddle x F1, DNV-RP-C203 App. B Table B-1"
    saddle_cases = [c for c in ecases if saddle_hand(c) > crown_hand(c)]
    run(
        group,
        "efthymiou_ty_axial_chord_saddle_scf",
        saddle_cases,
        [
            Member(sname, saddle_hand),
            Member(
                "structural/structural_analysis/connection_scf.py:efthymiou_chord_saddle_axial_scf",
                lambda c: efthymiou_chord_saddle_axial_scf(
                    c["d"] / c["D"], c["D"] / (2 * c["T"]), c["t"] / c["T"], c["theta"], c["alpha"]
                ),
            ),
            Member(
                "fatigue/scf_library.py:efthymiou_ty_axial(scf_chord), saddle governing",
                lib,
                bound=half(3),
                note="rounded to 3 decimals",
            ),
        ],
        sname,
    )


# ======================================================= 4. soil resistance
def group_soil() -> None:
    from digitalmodel.geotechnical import anchors, crosscheck, mudmat, piles, spudcan
    from digitalmodel.geotechnical.pile_capacity import (
        alpha_method_capacity,
        alpha_method_capacity_multilayer,
    )
    from digitalmodel.geotechnical.pile_resistance import capped_sand_friction
    from digitalmodel.installation.pipelay.integrity import minimum_route_radius
    from digitalmodel.subsea.pipeline.buckling_common import CommonBucklingCaculations
    from digitalmodel.subsea.pipeline.global_buckling.axial_profile import (
        friction_force_per_length,
    )
    from digitalmodel.subsea.pipeline.lateral_buckling import LateralBuckling
    from digitalmodel.subsea.pipeline.upheaval_buckling import UpheavalBuckling

    group = "soil_resistance"

    # ---- clay unit skin friction, API RP 2GEO alpha method
    def cmaker(r):
        return dict(
            su=loguniform(r, 5.0, 300.0),
            sv=loguniform(r, 5.0, 800.0),
            D=r.uniform(0.6, 3.0),
            L=r.uniform(10.0, 120.0),
            gamma=r.uniform(5.0, 10.0),
        )

    cc = rng_cases(SEED + 30, cmaker)

    def alpha_hand(c):
        psi = c["su"] / c["sv"]
        a = 0.5 * psi ** (-0.5) if psi <= 1.0 else 0.5 * psi ** (-0.25)
        return min(a, 1.0) * c["su"]

    hname = "hand: API RP 2GEO alpha, f = alpha Su, alpha <= 1"
    run(
        group,
        "clay_unit_skin_friction_alpha",
        cc,
        [
            Member(hname, alpha_hand),
            Member(
                "geotechnical/piles.py:skin_friction_clay",
                lambda c: piles.skin_friction_clay(c["su"], c["sv"]).unit_friction_kpa,
            ),
            Member(
                "geotechnical/pile_capacity.py:alpha_method_capacity",
                lambda c: alpha_method_capacity(
                    c["D"], c["L"], c["su"], c["sv"], tip_condition="closed"
                ).unit_skin_friction_kpa,
            ),
            Member(
                "geotechnical/pile_capacity.py:alpha_method_capacity_multilayer",
                lambda c: alpha_method_capacity_multilayer(
                    c["D"], [(c["L"], c["su"], c["sv"])], tip_condition="closed"
                ).unit_skin_friction_kpa,
            ),
        ],
        hname,
    )

    # ---- integrated shaft friction in uniform clay (200 midpoint slices)
    def shaft_layers(c, n=200):
        step = c["L"] / n
        return [(step, c["su"], c["gamma"] * step * (i + 0.5)) for i in range(n)]

    def shaft_hand(c, n=200):
        return math.pi * c["D"] * math.fsum(
            alpha_hand(dict(su=c["su"], sv=sv)) * h for h, _, sv in shaft_layers(c, n)
        )

    run(
        group,
        "clay_shaft_capacity_integrated",
        cc,
        [
            Member("hand: pi D sum(alpha Su dz)", shaft_hand),
            Member(
                "geotechnical/crosscheck.py:axial_clay(digitalmodel)",
                lambda c: crosscheck.axial_clay(
                    diameter_m=c["D"], length_m=c["L"], su_kpa=c["su"],
                    effective_unit_weight_kn_m3=c["gamma"], library="digitalmodel",
                ).shaft_kn,
            ),
            Member(
                "geotechnical/pile_capacity.py:alpha_method_capacity_multilayer (200 layers)",
                lambda c: alpha_method_capacity_multilayer(
                    c["D"], shaft_layers(c), tip_condition="closed"
                ).skin_friction_kn,
            ),
        ],
        "hand: pi D sum(alpha Su dz)",
    )

    # ---- clay end bearing on the full base, Nc Su pi D^2 / 4 (Nc = 9)
    def base_hand(c):
        return 9.0 * c["su"] * math.pi * c["D"] ** 2 / 4

    def suction_base(c):
        res = anchors.suction_anchor_capacity(c["D"], c["L"], c["su"], alpha=0.65, nc=9.0)
        return res.plug_uplift_capacity_kn - 0.65 * c["su"] * math.pi * c["D"] * c["L"]

    bname = "hand: Nc Su pi D^2 / 4"
    run(
        group,
        "clay_end_bearing_full_base",
        cc,
        [
            Member(bname, base_hand),
            Member(
                "geotechnical/piles.py:end_bearing_clay x A",
                lambda c: piles.end_bearing_clay(c["su"]).unit_bearing_kpa * math.pi * c["D"] ** 2 / 4,
            ),
            Member(
                "geotechnical/pile_capacity.py:alpha_method_capacity(closed)",
                lambda c: alpha_method_capacity(
                    c["D"], c["L"], c["su"], c["sv"], tip_condition="closed"
                ).end_bearing_kn,
            ),
            Member(
                "geotechnical/crosscheck.py:axial_clay(digitalmodel).base_kn",
                lambda c: crosscheck.axial_clay(
                    diameter_m=c["D"], length_m=c["L"], su_kpa=c["su"],
                    effective_unit_weight_kn_m3=c["gamma"], library="digitalmodel",
                ).base_kn,
            ),
            Member(
                "geotechnical/anchors.py:suction_anchor_capacity(plug uplift - outer friction)",
                suction_base,
            ),
        ],
        bname,
    )

    # ---- sand shaft friction min(K tan(delta) sigma', f_lim) = min(beta sigma', f_lim)
    def smaker(r):
        return dict(sv=loguniform(r, 5.0, 600.0), K=r.uniform(0.6, 1.2),
                    delta=r.uniform(20.0, 35.0), flim=r.uniform(50.0, 120.0))

    sc = rng_cases(SEED + 31, smaker)

    def beta_of(c):
        return c["K"] * math.tan(math.radians(c["delta"]))

    sname = "hand: min(beta sigma', f_lim)"
    run(
        group,
        "sand_unit_shaft_friction",
        sc,
        [
            Member(sname, lambda c: min(beta_of(c) * c["sv"], c["flim"])),
            Member(
                "geotechnical/piles.py:skin_friction_sand (API RP 2GEO Eq. 21)",
                lambda c: piles.skin_friction_sand(
                    c["sv"],
                    piles.SandDesignParameters(beta_of(c), c["flim"], 20.0, 5000.0, "audit"),
                ).unit_friction_kpa,
            ),
            Member(
                "geotechnical/pile_resistance.py:capped_sand_friction",
                lambda c: capped_sand_friction(c["sv"], c["delta"], c["K"], c["flim"]),
            ),
        ],
        sname,
    )

    # ---- bearing capacity factors Nq, Ngamma (Brinch Hansen 1970)
    def nmaker(r):
        return dict(phi=r.uniform(15.0, 45.0), B=r.uniform(4.0, 20.0), gamma=r.uniform(6.0, 11.0))

    nc = rng_cases(SEED + 32, nmaker)

    def nq_hand(c):
        p = math.radians(c["phi"])
        return math.exp(math.pi * math.tan(p)) * math.tan(math.pi / 4 + p / 2) ** 2

    def spud_ng(c):
        return spudcan.sand_resistance_kpa(c["B"], 0.0, c["gamma"], c["phi"]) / (
            0.3 * c["gamma"] * c["B"]
        )

    def spud_nq(c):
        d = c["B"]
        q1 = spudcan.sand_resistance_kpa(c["B"], d, c["gamma"], c["phi"])
        q0 = spudcan.sand_resistance_kpa(c["B"], 0.0, c["gamma"], c["phi"])
        return (q1 - q0) / (1.2 * c["gamma"] * d * 1.1)

    run(
        group,
        "bearing_factor_Nq",
        nc,
        [
            Member("hand: exp(pi tan phi) tan^2(45 + phi/2)", nq_hand),
            Member("geotechnical/mudmat.py:bearing_capacity_factors",
                   lambda c: mudmat.bearing_capacity_factors(c["phi"])[1]),
            Member("geotechnical/spudcan.py:sand_resistance_kpa (back-calculated)", spud_nq,
                   bound=lambda c, v: 1e-9 * abs(v)),
        ],
        "hand: exp(pi tan phi) tan^2(45 + phi/2)",
    )
    run(
        group,
        "bearing_factor_Ngamma",
        nc,
        [
            Member("hand: 1.5 (Nq - 1) tan phi", lambda c: 1.5 * (nq_hand(c) - 1) * math.tan(math.radians(c["phi"]))),
            Member("geotechnical/mudmat.py:bearing_capacity_factors",
                   lambda c: mudmat.bearing_capacity_factors(c["phi"])[2]),
            Member("geotechnical/spudcan.py:sand_resistance_kpa (back-calculated)", spud_ng),
        ],
        "hand: 1.5 (Nq - 1) tan phi",
    )

    # ---- pipe-soil Coulomb friction per length, F = mu W
    def fmaker(r):
        return dict(W=loguniform(r, 100.0, 20000.0), mu=r.uniform(0.2, 1.2), F=loguniform(r, 1e4, 1e6))

    fc = rng_cases(SEED + 33, fmaker)

    def cfg(c, key):
        return {"pipeline": {
            "pipe_properties": [],
            "system_properties": {"mass": {"water": {"with_internal_fluid": c["W"]}}},
            "soil": {key: c["mu"], "axial_breakout_friction_coeff": c["mu"],
                     "lateral_breakout_friction_coeff": c["mu"]},
        }}

    pname = "subsea/pipeline/global_buckling/axial_profile.py:friction_force_per_length"
    run(
        group,
        "pipe_soil_coulomb_friction",
        fc,
        [
            Member(pname, lambda c: friction_force_per_length(c["W"], c["mu"])),
            Member(
                "subsea/pipeline/buckling_common.py:CommonBucklingCaculations.get_friction_force",
                lambda c: CommonBucklingCaculations.get_friction_force(None, cfg(c, "x"))["lateral"],
                note="normal force read from system_properties mass in water",
            ),
            Member(
                "subsea/pipeline/lateral_buckling.py:LateralBuckling.get_friction_force",
                lambda c: LateralBuckling.get_friction_force(None, cfg(c, "x"))["axial"],
                note="normal force read from system_properties mass in water",
            ),
            Member(
                "subsea/pipeline/upheaval_buckling.py:UpheavalBuckling.get_friction_force",
                lambda c: UpheavalBuckling.get_friction_force(None, cfg(c, "friction_coefficient"))["axial"],
                note="normal force read from system_properties mass in water",
            ),
            Member(
                "installation/pipelay/integrity.py:minimum_route_radius (S W = F / R)",
                lambda c: c["F"] / minimum_route_radius(c["F"], c["mu"], c["W"]),
            ),
        ],
        pname,
    )


# ========================================================= 5. vessel motion
def group_vessel_motion() -> None:
    import numpy as np

    from digitalmodel.data_systems.data_procurement.vessel.client import VesselClient
    from digitalmodel.hydrodynamics.capytaine import screening
    from digitalmodel.hydrodynamics.diffraction.long_wave_limits import dynamic_amplification
    from digitalmodel.hydrodynamics.diffraction.roll_damping import CriticalDampingBasis
    from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
        encounter_frequency as fs_encounter,
    )
    from digitalmodel.naval_architecture import seakeeping as sk
    from digitalmodel.orcaflex.installation_analysis import DAFInput
    from digitalmodel.solvers.openfoam.validation.floating_body import hydrostatic_heave_period
    from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.stiffness import (
        StiffnessAnalyzer,
    )
    from digitalmodel.solvers.orcaflex.mooring_analysis.natural_periods import natural_period

    group = "vessel_motion"

    # ---- undamped SDOF natural period, T = 2 pi sqrt((m + a) / k)
    def maker(r):
        m = loguniform(r, 1.0e5, 3.0e8)
        return dict(m=m, a=m * r.uniform(0.0, 1.5), k=m * loguniform(r, 1e-4, 1.0))

    cases = rng_cases(SEED + 40, maker)
    nname = "solvers/orcaflex/mooring_analysis/natural_periods.py:natural_period"

    def capy(c):
        periods = np.array([0.01, 1.0e5])
        return screening.natural_period(periods, np.array([c["a"], c["a"]]), c["m"], c["k"])

    def stiff(c):
        matrix = np.diag([c["k"] / 1000.0] * 3)
        added = (c["a"] / 1000.0,) * 3
        return StiffnessAnalyzer().estimate_natural_periods(matrix, c["m"] / 1000.0, added)["heave"]

    run(
        group,
        "sdof_natural_period",
        cases,
        [
            Member(nname, lambda c: natural_period(c["m"], c["a"], c["k"])),
            Member(
                "solvers/openfoam/validation/floating_body.py:hydrostatic_heave_period",
                lambda c: hydrostatic_heave_period(c["m"], c["k"], c["a"]),
            ),
            Member(
                "hydrodynamics/diffraction/roll_damping.py:CriticalDampingBasis.natural_period",
                lambda c: CriticalDampingBasis(c["k"], c["m"], c["a"]).natural_period,
            ),
            Member(
                "orcaflex/installation_analysis.py:DAFInput.natural_period",
                lambda c: DAFInput(
                    lifted_mass_kg=c["m"], added_mass_factor=c["a"] / c["m"],
                    sling_stiffness_kN_per_m=c["k"] / 1000.0,
                ).natural_period,
            ),
            Member(
                "hydrodynamics/capytaine/screening.py:natural_period (flat A(T))",
                capy,
                bound=lambda c, v: 1e-6 * abs(v),
                note="fixed-point iteration, tolerance 1e-6 relative",
            ),
            Member(
                "solvers/orcaflex/mooring_analysis/comprehensive_analysis/stiffness.py:"
                "StiffnessAnalyzer.estimate_natural_periods",
                stiff,
            ),
        ],
        nname,
    )

    # ---- heave from waterplane stiffness rho g Awp (no added mass)
    def hmaker(r):
        L = r.uniform(30.0, 330.0)
        B = L * r.uniform(0.12, 0.2)
        Td = r.uniform(3.0, 22.0)
        return dict(L=L, B=B, Td=Td, disp=1.025 * L * B * Td * r.uniform(0.6, 0.85))

    hc = rng_cases(SEED + 41, hmaker)

    def awp(c):
        return c["L"] * c["B"] * 0.9

    run(
        group,
        "heave_period_waterplane_own_constant",
        hc,
        [
            Member(
                nname,
                lambda c: natural_period(c["disp"] * 1000.0, 0.0, 1025.0 * G0 * awp(c)),
            ),
            Member(
                "naval_architecture/seakeeping.py:natural_heave_period",
                lambda c: sk.natural_heave_period(c["disp"], awp(c)),
                ref=lambda c: natural_period(c["disp"] * 1000.0, 0.0, 1025.0 * 9.81 * awp(c)),
                note="g = 9.81, rho = 1025 (module constants)",
            ),
        ],
        nname,
    )
    run(
        group,
        "heave_period_waterplane_g_variant",
        hc,
        [
            Member(nname, lambda c: natural_period(c["disp"] * 1000.0, 0.0, 1025.0 * G0 * awp(c))),
            Member("naval_architecture/seakeeping.py:natural_heave_period",
                   lambda c: sk.natural_heave_period(c["disp"], awp(c))),
        ],
        nname,
    )

    # ---- box heave with A33 = M: T = 2 pi sqrt(2 Td / g) (stated variant of the client)
    def client_periods(c, gm=2.0, gml=200.0):
        hydro = {
            "gm_metacentric_height": gm,
            "gml_longitudinal_metacentric_height": gml,
            "radii_of_gyration": {"roll": 0.38 * c["B"], "pitch": 0.25 * c["L"], "yaw": 0.25 * c["L"]},
        }
        return VesselClient.calculate_natural_periods(None, {"draft": c["Td"]}, hydro, c["Td"])

    def box(c, g):
        m = 1025.0 * c["L"] * c["B"] * c["Td"]
        return natural_period(m, m, 1025.0 * g * c["L"] * c["B"])

    run(
        group,
        "heave_period_box_added_mass_equal_mass",
        hc,
        [
            Member(nname + " (box, a = m, g = 9.81)", lambda c: box(c, 9.81)),
            Member(
                "data_systems/data_procurement/vessel/client.py:VesselClient.calculate_natural_periods(heave)",
                lambda c: client_periods(c)["heave"],
                note="stated form 2 pi sqrt(Td / (0.5 g)), g = 9.81",
            ),
        ],
        nname + " (box, a = m, g = 9.81)",
    )

    # ---- roll and pitch from radius of gyration, T = 2 pi k / sqrt(g GM)
    def rmaker(r):
        L = r.uniform(30.0, 330.0)
        return dict(L=L, B=L * r.uniform(0.12, 0.2), Td=r.uniform(3.0, 22.0),
                    gm=r.uniform(0.3, 6.0), gml=r.uniform(50.0, 500.0))

    rc = rng_cases(SEED + 42, rmaker)

    def rot_hand(k, gm, g):
        return 2 * math.pi * k / math.sqrt(g * gm)

    for dof, kfac, span, gmkey in (("roll", 0.38, "B", "gm"), ("pitch", 0.25, "L", "gml")):
        hname = f"hand: 2 pi k / sqrt(g GM) ({dof}, g = 9.80665)"
        if dof == "roll":
            sk_fn = lambda c: sk.natural_roll_period(c["B"], c["gm"], kxx_m=0.38 * c["B"])  # noqa: E731
        else:
            sk_fn = lambda c: sk.natural_pitch_period(c["L"], c["gml"], 1.0, kyy_m=0.25 * c["L"])  # noqa: E731
        run(
            group,
            f"{dof}_period_gyradius_own_constant",
            rc,
            [
                Member(hname, lambda c, f=kfac, s=span, k=gmkey: rot_hand(f * c[s], c[k], G0)),
                Member(
                    f"naval_architecture/seakeeping.py:natural_{dof}_period",
                    sk_fn,
                    ref=lambda c, f=kfac, s=span, k=gmkey: rot_hand(f * c[s], c[k], 9.81),
                    note="g = 9.81 module constant",
                ),
                Member(
                    f"data_systems/data_procurement/vessel/client.py:VesselClient.calculate_natural_periods({dof})",
                    lambda c, d=dof: client_periods(c, c["gm"], c["gml"])[d],
                    ref=lambda c, f=kfac, s=span, k=gmkey: rot_hand(f * c[s], c[k], 9.81),
                    note="g = 9.81 literal",
                ),
            ],
            hname,
        )

    # ---- encounter frequency, deep water, omega_e = omega - (omega^2/g) U cos(mu)
    def emaker(r):
        return dict(w=r.uniform(0.2, 2.0), U=r.uniform(0.0, 12.0), mu=r.uniform(0.0, 180.0))

    ec = rng_cases(SEED + 43, emaker)
    sname = "naval_architecture/seakeeping.py:encounter_frequency"
    run(
        group,
        "encounter_frequency_deep_water",
        ec,
        [
            Member(sname, lambda c: sk.encounter_frequency(c["w"], c["U"], c["mu"])),
            Member(
                "hydrodynamics/parametric_hull_analysis/forward_speed.py:encounter_frequency",
                lambda c: float(
                    fs_encounter(np.array([c["w"]]), c["U"], np.array([math.radians(c["mu"])]))[0, 0]
                ),
                note="g = 9.81 default, deep water",
            ),
        ],
        sname,
    )

    # ---- undamped SDOF amplification 1 / |1 - r^2|
    def amaker(r):
        wn = r.uniform(0.2, 2.0)
        ratio = r.choice((r.uniform(0.05, 0.9), r.uniform(1.1, 4.0)))
        return dict(wn=wn, w=wn * ratio)

    ac = rng_cases(SEED + 44, amaker)
    aname = "hand: 1 / |1 - (w/wn)^2|"
    run(
        group,
        "undamped_amplification",
        ac,
        [
            Member(aname, lambda c: 1.0 / abs(1.0 - (c["w"] / c["wn"]) ** 2)),
            Member(
                "hydrodynamics/diffraction/long_wave_limits.py:dynamic_amplification",
                lambda c: dynamic_amplification(c["w"], c["wn"]),
            ),
            Member(
                "naval_architecture/seakeeping.py:simple_heave_rao(damping_ratio=0)",
                lambda c: sk.simple_heave_rao(c["w"], c["wn"], 0.0),
            ),
        ],
        aname,
    )


# ========================================================= 6. heat transfer
def group_heat() -> None:
    from digitalmodel.alt_fuel_ship_sizing.lh2_fuel_chain import TankParameters
    from digitalmodel.thermal import lumped_network as ln

    group = "heat_transfer"

    def maker(r):
        ri = r.uniform(0.05, 0.6)
        t_steel = r.uniform(0.008, 0.05)
        t_ins = r.uniform(0.01, 0.12)
        return dict(
            ri=ri, r1=ri + t_steel, r2=ri + t_steel + t_ins,
            ks=r.uniform(40.0, 50.0), kins=r.uniform(0.02, 0.3),
            hi=loguniform(r, 50.0, 5000.0), ho=loguniform(r, 5.0, 1500.0),
            L=r.uniform(1.0, 100.0),
            Re=loguniform(r, 1.0e4, 1.0e6), Pr=loguniform(r, 0.7, 150.0),
            k=r.uniform(0.1, 0.7), Dh=r.uniform(0.05, 1.0),
            ReL=loguniform(r, 200.0, 5.0e5), ReT=loguniform(r, 5.0e5, 1.0e8),
            Tamb=r.uniform(270.0, 320.0), Tst=r.uniform(20.0, 240.0),
            U=r.uniform(0.01, 2.0), A=r.uniform(10.0, 3000.0),
        )

    cases = rng_cases(SEED + 50, maker)

    run(
        group,
        "cylinder_conduction_resistance",
        cases,
        [
            Member("hand: ln(ro/ri) / (2 pi k L)",
                   lambda c: math.log(c["r1"] / c["ri"]) / (2 * math.pi * c["ks"] * c["L"])),
            Member("thermal/lumped_network.py:cylinder_resistance",
                   lambda c: ln.cylinder_resistance(c["ri"], c["r1"], c["ks"], c["L"])),
        ],
        "hand: ln(ro/ri) / (2 pi k L)",
    )

    def u_hand(c):  # overall U referred to the outer surface of an insulated pipe
        ao = 2 * math.pi * c["r2"]
        r_total = (
            1 / (c["hi"] * 2 * math.pi * c["ri"])
            + math.log(c["r1"] / c["ri"]) / (2 * math.pi * c["ks"])
            + math.log(c["r2"] / c["r1"]) / (2 * math.pi * c["kins"])
            + 1 / (c["ho"] * ao)
        )
        return 1 / (r_total * ao)

    def u_network(c):
        L = c["L"]
        r_tot = ln.series_resistance(
            ln.plane_wall_resistance(1.0, c["hi"], 2 * math.pi * c["ri"] * L),
            ln.cylinder_resistance(c["ri"], c["r1"], c["ks"], L),
            ln.cylinder_resistance(c["r1"], c["r2"], c["kins"], L),
            ln.plane_wall_resistance(1.0, c["ho"], 2 * math.pi * c["r2"] * L),
        )
        return 1 / (r_tot * 2 * math.pi * c["r2"] * L)

    run(
        group,
        "insulated_pipe_u_value_outer",
        cases,
        [
            Member("hand: 1 / (A_o sum R'), A_o = 2 pi r_o", u_hand),
            Member("thermal/lumped_network.py:series_resistance of conduction and film terms",
                   u_network, note="film 1/(hA) as plane_wall_resistance(1, h, A)"),
        ],
        "hand: 1 / (A_o sum R'), A_o = 2 pi r_o",
    )

    def db_hand(c, n):
        return 0.023 * c["Re"] ** 0.8 * c["Pr"] ** n * c["k"] / c["Dh"]

    def gn_hand(c):
        f8 = (0.790 * math.log(c["Re"]) - 1.64) ** -2 / 8
        nu = f8 * (c["Re"] - 1000) * c["Pr"] / (1 + 12.7 * math.sqrt(f8) * (c["Pr"] ** (2 / 3) - 1))
        return nu * c["k"] / c["Dh"]

    def db(c, mode):
        return ln.dittus_boelter(c["Re"], c["Pr"], c["k"], c["Dh"], 20 * c["Dh"], fluid_mode=mode).h_w_m2k

    def gn(c):
        return ln.gnielinski(c["Re"], c["Pr"], c["k"], c["Dh"], 20 * c["Dh"]).h_w_m2k

    run(group, "dittus_boelter_heating_h", cases,
        [Member("hand: 0.023 Re^0.8 Pr^0.4 k/Dh", lambda c: db_hand(c, 0.4)),
         Member("thermal/lumped_network.py:dittus_boelter(heating)", lambda c: db(c, "heating"))],
        "hand: 0.023 Re^0.8 Pr^0.4 k/Dh")
    run(group, "dittus_boelter_cooling_h", cases,
        [Member("hand: 0.023 Re^0.8 Pr^0.3 k/Dh", lambda c: db_hand(c, 0.3)),
         Member("thermal/lumped_network.py:dittus_boelter(cooling)", lambda c: db(c, "cooling"))],
        "hand: 0.023 Re^0.8 Pr^0.3 k/Dh")
    run(group, "gnielinski_h", cases,
        [Member("hand: Gnielinski with f = (0.790 ln Re - 1.64)^-2", gn_hand),
         Member("thermal/lumped_network.py:gnielinski", gn)],
        "hand: Gnielinski with f = (0.790 ln Re - 1.64)^-2")
    run(group, "duct_correlation_variant", cases,
        [Member("thermal/lumped_network.py:gnielinski", gn),
         Member("thermal/lumped_network.py:dittus_boelter(heating)", lambda c: db(c, "heating"))],
        "thermal/lumped_network.py:gnielinski")

    run(group, "flat_plate_laminar_h", cases,
        [Member("hand: 0.664 Re^0.5 Pr^(1/3) k/L",
                lambda c: 0.664 * math.sqrt(c["ReL"]) * c["Pr"] ** (1 / 3) * c["k"] / c["L"]),
         Member("thermal/lumped_network.py:flat_plate_laminar",
                lambda c: ln.flat_plate_laminar(c["ReL"], c["Pr"], c["k"], c["L"]).h_w_m2k)],
        "hand: 0.664 Re^0.5 Pr^(1/3) k/L")
    pr60 = [dict(c, Pr=min(c["Pr"], 60.0)) for c in cases]
    run(group, "flat_plate_turbulent_h", pr60,
        [Member("hand: (0.037 Re^0.8 - 871) Pr^(1/3) k/L",
                lambda c: (0.037 * c["ReT"] ** 0.8 - 871) * c["Pr"] ** (1 / 3) * c["k"] / c["L"]),
         Member("thermal/lumped_network.py:flat_plate_turbulent",
                lambda c: ln.flat_plate_turbulent(c["ReT"], c["Pr"], c["k"], c["L"]).h_w_m2k)],
        "hand: (0.037 Re^0.8 - 871) Pr^(1/3) k/L")

    # ---- steady heat flow through a U-value: Q = U A dT = dT / R, R = 1/(U A)
    def lh2_q(c):
        tank = TankParameters(u_value_w_per_m2_k=c["U"], ambient_temperature_k=c["Tamb"])
        return tank.heat_flux_w_per_m2(c["Tst"]) * c["A"]

    run(group, "steady_heat_flow_u_value", cases,
        [Member("hand: U A (T_amb - T_st)", lambda c: c["U"] * c["A"] * (c["Tamb"] - c["Tst"])),
         Member("alt_fuel_ship_sizing/lh2_fuel_chain.py:TankParameters.heat_flux_w_per_m2 x A", lh2_q)],
        "hand: U A (T_amb - T_st)")
    run(group, "node_temperature_from_u_value", cases,
        [Member("hand: T_amb", lambda c: c["Tamb"]),
         Member("thermal/lumped_network.py:node_temperature(T_st, Q_lh2, 1/(U A))",
                lambda c: ln.node_temperature(c["Tst"], lh2_q(c), 1 / (c["U"] * c["A"])))],
        "hand: T_amb")


def main() -> None:
    group_weld_bolt()
    group_padeye()
    group_tubular_joint()
    group_soil()
    group_vessel_motion()
    group_heat()
    OUT.parent.mkdir(parents=True, exist_ok=True)
    with OUT.open("w", newline="", encoding="utf-8") as fh:
        writer = csv.DictWriter(
            fh,
            fieldnames=[
                "group",
                "formula",
                "member",
                "case",
                "value",
                "reference_member",
                "rel_diff",
            ],
            lineterminator="\n",
        )
        writer.writeheader()
        writer.writerows(ROWS)
    by_formula = defaultdict(list)
    for (group, formula, member), item in SUMMARY.items():
        by_formula[(group, formula)].append((member, item))
    for (group, formula), items in by_formula.items():
        print(f"\n[{group}] {formula}")
        for member, (ref_name, (rel, case, bound), failures, note) in items:
            if member == ref_name:
                continue
            flag = (
                "within bound" if abs(rel) <= max(bound, 1e-9) else "EXCEEDS 1e-9/bound"
            )
            extra = f"; {failures} errors" if failures else ""
            print(
                f"  max|rel| {abs(rel):.3e} (signed {rel:+.3e}, case {case}, bound {max(bound, 1e-9):.1e}) "
                f"{flag}{extra}\n    {member}  vs  {ref_name}"
                + (f"\n    note: {note}" if note else "")
            )
    print(f"\nwrote {len(ROWS)} rows to {OUT.relative_to(ROOT)}")


if __name__ == "__main__":
    main()
    from _split import split_by_group

    split_by_group(OUT)
