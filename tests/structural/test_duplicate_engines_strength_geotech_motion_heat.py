"""One test per duplicated calculation: weld/bolt, padeye, tubular joint, soil
resistance, vessel motion, heat transfer (PRO-119).

Each test runs every member of its group on the same inline cases and asserts
that members of the same formula and variant agree (1e-9 relative, or the
member's stated solver tolerance or output rounding). Where a group has one
implementation of a quantity, the comparator is an independent closed-form hand
value. Members of a different standard, edition or with a fixed constant must
state it in their docstring, and the size of the difference is pinned. Audit and
inventory: ``scripts/audits/duplicate_engines/strength_geotech_motion_heat.py``.
"""

from __future__ import annotations

import inspect
import math
from pathlib import Path

import numpy as np
import pytest

REL = 1e-9
G0 = 9.80665
IN = 0.0254
LBF = 4.4482216152605
PSI = LBF / IN**2


def _rel(value: float, ref: float) -> float:
    return abs(value - ref) / abs(ref)


# ------------------------------------------------------------ weld and bolt
WELD_CASES = [  # P kN, line length B mm (L = 2B), fillet leg mm, plate t mm
    (100.0, 200.0, 8.0, 20.0),
    (5.0, 80.0, 4.0, 10.0),
    (2000.0, 400.0, 16.0, 60.0),
    (450.0, 150.0, 10.0, 35.0),
]
BOLT_CASES = [(1.0e4, 0.5, 4), (2.5e5, 1.25, 8), (1.0e3, 0.25, 1), (5.0e5, 2.0, 12)]


def _flange_case(b0, od, m, y, p):
    return {
        "flange_type": "integral",
        "units": "US_customary",
        "geometry": {"A": 22.0, "B": 16.0, "C": 20.25, "t": 1.75,
                     "g0": 0.75, "g1": 0.75, "h": 0.375},
        "bolts": {"count": 16, "diameter": 1.0, "root_area": 0.566,
                  "Sa": 20000.0, "Sb": 20000.0},
        "gasket": {"m": m, "y": y, "b0": b0, "outer_diameter": od, "inner_diameter": 16.25},
        "design": {"P": p, "temperature_F": None,
                   "Sf_operating": 20000.0, "Sf_seating": 20000.0,
                   "Sn_operating": 20000.0, "Sn_seating": 20000.0,
                   "hub_stress_multiplier": 1.5,
                   "E_operating": 27.9e6, "E_seating": 27.9e6},
    }


def test_weld_and_bolt_strength_members_agree(monkeypatch):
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

    # Direct shear on the effective throat, tau = P / (L a), a = leg / sqrt(2).
    for p, b, leg, t in WELD_CASES:
        a = leg / math.sqrt(2.0)
        ref = p * 1000.0 / (2.0 * b * a)
        values = {
            "weld_throat_check": weld_throat_check(p * 1000.0, 2 * b, a, 1.0)["demand_psi"],
            "assess_padeye": next(
                c.demand_mpa
                for c in assess_padeye(
                    PlateGeometry(t, 50.0, 52.0, 200.0, 150.0),
                    SlingLoad(p, 1.0, 1.0, "test"),
                    PadeyeAllowables(),
                    DirectWeld(2 * b, a),
                ).checks
                if c.name == "weld_direct_shear"
            ),
            "welded_study.demands": ws.demands(
                ws.Geometry(b, 2 * b, 0.0, b, 0.1 * b, leg, "test"),
                ws.Load(p * 1000.0, 1.0, 1, "test"),
                t, 1.0, 1.0, 0.0, 1,
            )["throat_ksi"],
        }
        for name, value in values.items():
            assert _rel(value, ref) <= REL, name
    # Throat = leg / sqrt(2) exactly (PRO-139: the rounded 0.707 was replaced).
    assert dc.Hardware().weld_throat_in == pytest.approx(0.120 / math.sqrt(2.0), rel=1e-15)
    assert "sqrt(2)" in inspect.getdoc(dc.Hardware)

    # Bolt and pin shear on the nominal area, tau = V / (n pi d^2 / 4).
    for v, d, n in BOLT_CASES:
        ref = v / (n * math.pi * d**2 / 4)
        spec = dc.Hardware(pin_diameter_in=d, bolt_diameter_in=d,
                           bolt_area_in2=0.5 * math.pi * d**2 / 4)
        values = {
            "bolt_shear_check": bolt_shear_check(v, d, n, 1.0)["demand_psi"],
            # n counts bolts. A pin in single shear takes one bolt's share.
            "pin_shear_check": pin_shear_check(v / n, d, 1, 1.0)["demand_psi"],
            "clevis (2 planes)": dc.clevis(2.0 * v / n, spec)["pin_shear"]["demand_psi"],
        }
        for name, value in values.items():
            assert _rel(value, ref) <= REL, name
    assert "pi d^2/4" in inspect.getdoc(bolt_shear_check)
    assert "P/(L a)" in inspect.getdoc(weld_throat_check)

    # Gasket design loads, ASME VIII-1 App. 2 2-5(c): pi in both members since
    # PRO-139 (desk decision); they agree exactly.
    monkeypatch.setenv("LLM_WIKI_PATH", str(Path(__file__).resolve().parents[2]))
    for b0, od, m, y, p in [(0.375, 17.75, 3.0, 10000.0, 100.0), (0.2, 17.0, 2.0, 3700.0, 1500.0),
                            (0.5, 18.9, 3.75, 26000.0, 3000.0)]:
        bw = b0 if b0 <= 0.25 else 0.5 * math.sqrt(b0)
        g = (od + 16.25) / 2 if b0 <= 0.25 else od - 2 * bw
        loads = analyze(_flange_case(b0, od, m, y, p))["bolt_loads"]
        res = check_bolt_up(BoltUp(
            facing="rf_spiral_wound", bolt_count=16, bolt_area_m2=0.566 * IN**2,
            bolt_diameter_m=IN, target_bolt_stress_pa=40000.0 * PSI,
            maximum_bolt_stress_pa=60000.0 * PSI, minimum_bolt_stress_pa=20000.0 * PSI,
            nut_factor=0.2,
            gasket_contact_area_m2=math.pi / 4 * (od**2 - 16.25**2) * IN**2,
            gasket_seating_min_pa=1.0, gasket_operating_min_pa=1.0, gasket_max_pa=1e12,
            retained_load_fraction=0.8, flange_load_limit_n=1e12, pressure_pa=p * PSI,
            gasket_inside_diameter_m=16.25 * IN * 0.999, effective_gasket_width_m=bw * IN,
            gasket_reaction_diameter_m=g * IN, gasket_m=m, gasket_y_pa=y * PSI,
        ))
        wm2_exact = math.pi * bw * g * y
        wm1_exact = math.pi / 4 * g**2 * p + 2 * bw * math.pi * g * m * p
        assert _rel(res.seating_design_load_n / LBF, wm2_exact) <= REL
        assert _rel(res.operating_design_load_n / LBF, wm1_exact) <= REL
        assert _rel(loads["Wm2"], wm2_exact) <= REL
        assert _rel(loads["Wm1"], wm1_exact) <= REL
    doc = inspect.getdoc(analyze)
    assert "pi" in doc and "not established" in doc

    # Assembly load and torque, PCC-1-2019 sec. 12 (single member, hand check).
    n, d, s, k = 16, 0.024, 300e6, 0.16
    area = 0.75 * math.pi * d**2 / 4
    res = check_bolt_up(BoltUp(
        facing="rtj", bolt_count=n, bolt_area_m2=area, bolt_diameter_m=d,
        target_bolt_stress_pa=s, maximum_bolt_stress_pa=2 * s, minimum_bolt_stress_pa=s / 2,
        nut_factor=k, gasket_contact_area_m2=0.01, gasket_seating_min_pa=1.0,
        gasket_operating_min_pa=1.0, gasket_max_pa=1e15, retained_load_fraction=1.0,
        flange_load_limit_n=1e15, pressure_pa=0.0, gasket_inside_diameter_m=0.1,
        effective_gasket_width_m=0.005, gasket_reaction_diameter_m=0.12,
        gasket_m=3.0, gasket_y_pa=1e6,
    ))
    assert _rel(res.assembly_load_n, n * area * s) <= REL
    assert _rel(res.torque_per_bolt_nm, k * area * s * d) <= REL


# ------------------------------------------------------------------- padeye
PADEYE_CASES = [  # P kN, t mm, pin mm, hole mm, outer radius mm, fy MPa
    (490.5, 40.0, 75.0, 78.0, 120.0, 355.0),
    (50.0, 20.0, 29.0, 30.0, 24.0, 235.0),
    (5000.0, 100.0, 120.0, 150.0, 262.5, 460.0),
    (1200.0, 60.0, 90.0, 100.0, 110.0, 420.0),
]


def test_padeye_members_agree():
    from digitalmodel.lifting_lug.assessment import PlateGeometry
    from digitalmodel.lifting_lug.code_checks import N001_BETA, Padeye, dnv_273_checks, n001_checks
    from digitalmodel.lifting_lug.mechanics import plate_demands_mpa
    from digitalmodel.lifting_lug.workflow import lug_checks
    from digitalmodel.structural.parachute import deployment_checks as dc

    for p, t, pin, hole, r, fy in PADEYE_CASES:
        mech = plate_demands_mpa(p, t, pin, hole, 2 * r, r)
        assert _rel(mech.pin_bearing, p * 1000 / (pin * t)) <= REL
        assert _rel(mech.net_tension, p * 1000 / ((2 * r - hole) * t)) <= REL
        assert _rel(mech.shear_tearout, p * 1000 / (2 * (r - hole / 2) * t)) <= REL
        lug = lug_checks(p, t, pin, hole, r, fy)
        plate = PlateGeometry(t, pin, hole, 2 * r, r).demands(p)
        spec = dc.Hardware(pin_diameter_in=pin, plate_thickness_in=t, bolt_diameter_in=pin,
                           bolt_pitch_in=2 * pin, bolt_row_spacing_in=2 * pin,
                           bolt_area_in2=0.5 * math.pi * pin**2 / 4)
        pad = Padeye(t, pin, hole, r, fy)
        n001, dnv = n001_checks(pad, p, "pin_rotates"), dnv_273_checks(pad, p)
        bearing = {
            "lug_checks": lug[0].demand_mpa,
            "PlateGeometry": plate.pin_bearing,
            "clevis": dc.clevis(p * 1000.0, spec)["pin_bearing"]["demand_psi"],
            "bolt_group": dc.bolt_group((6 * p * 1000.0, 0, 0, 0, 0, 0), spec)[
                "plate_bearing"]["demand_psi"],
        }
        for name, value in bearing.items():
            assert _rel(value, mech.pin_bearing) <= REL, name
        # AISC ASD (1989) D3 limits the effective area. Recover the same
        # force from both stresses even when the geometric ligament is wider.
        effective = min(r - hole / 2, 4 * t, .8 * hole)
        assert _rel(lug[1].demand_mpa * 2 * effective * t, mech.net_tension * (2 * r - hole) * t) <= REL
        assert _rel(lug[1].allowable_mpa, .45 * fy) <= REL
        assert _rel(plate.net_tension, mech.net_tension) <= REL
        tearout = {
            "lug_checks": lug[2].demand_mpa,
            "PlateGeometry": plate.shear_tearout,
            "N001 / 1.7": n001[1]["demand_mpa"] / 1.7,
            "2.7-3 / 2.0": dnv[1]["demand_mpa"] / 2.0,
        }
        for name, value in tearout.items():
            assert _rel(value, mech.shear_tearout) <= REL, name
        # Standards differ in the tear-out coefficient (P.2.8 1.7, A.4 2.0): stated.
        assert n001[1]["demand_mpa"] / dnv[1]["demand_mpa"] == pytest.approx(0.85, rel=1e-12)
        assert "P.2.8" in n001[1]["clause"] and "A.4" in dnv[1]["clause"]

        # Loose-fit contact bearing: same 0.18 sqrt(...) form in both codes;
        # N001 puts beta (P.2.7.4) under the root.
        loose = Padeye(t, 0.8 * hole, hole, r, fy)
        hand = 0.18 * math.sqrt(p * 1000 * (1 / (0.8 * hole) - 1 / hole) * 210_000.0 / t)
        assert _rel(dnv_273_checks(loose, p)[0]["demand_mpa"], hand) <= REL
        assert _rel(n001_checks(loose, p, "pin_rotates")[0]["demand_mpa"], hand) <= REL
        for use, beta in N001_BETA.items():
            value = n001_checks(loose, p, use)[0]["demand_mpa"]
            assert _rel(value, hand * math.sqrt(beta)) <= REL, use


# ------------------------------------------------------------ tubular joint
JOINT_CASES = [  # D in, T in, d in, t in, theta deg, Fy ksi, FS Pc / Py
    (48.0, 1.5, 24.0, 0.75, 90.0, 50.0, 0.0),
    (36.0, 0.75, 30.0, 0.5, 45.0, 36.0, 0.2),
    (96.0, 1.2, 30.0, 1.0, 60.0, 60.0, -0.3),
    (24.0, 1.2, 6.0, 0.36, 30.0, 42.0, 0.1),
]


def test_tubular_joint_members_agree():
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

    # One implementation: API RP 2A-WSD (2007) Eq. 4.3-1 against a hand value.
    for D, T, d, t, theta, fy, lam in JOINT_CASES:
        inner = D - 2 * T
        py = fy * math.pi / 4 * (D**2 - inner**2)
        res = joint_strength_uc(
            JointGeometry(D, T, [theta], [d], [t]),
            JointLoads(axial_load=100.0), fy,
            ChordLoads(axial_load=lam * py / 1.6, ipb_moment=0.0, opb_moment=0.0),
            chord_fu=fy / 0.8 + 1.0,
        )
        beta, gamma = d / D, D / (2 * T)
        unit = fy * T**2 / (1.6 * math.sin(math.radians(theta)))
        qf_ax = max(0.0, 1 + 0.3 * lam - 0.8 * lam**2)
        qf_m = max(0.0, 1 + 0.2 * lam - 0.4 * lam**2)
        pa = (2.8 + min(20 + 0.8 * gamma, 36.0) * beta**1.6) * qf_ax * unit
        ma_ipb = (5 + 0.7 * gamma) * beta**1.2 * qf_m * unit * d
        ma_opb = (2.5 + (4.5 + 0.2 * gamma) * beta**2.6) * qf_m * unit * d
        assert _rel(res.allowable_axial, pa) <= REL
        assert _rel(res.allowable_ipb_moment, ma_ipb) <= REL
        assert _rel(res.allowable_opb_moment, ma_opb) <= REL

    # Efthymiou T/Y axial chord saddle with F1, DNV-RP-C203 App. B Table B-1.
    for D, T, d, t, theta, alpha in [(1000.0, 40.0, 500.0, 20.0, 90.0, 20.0),
                                     (1200.0, 25.0, 600.0, 20.0, 60.0, 6.0),
                                     (800.0, 20.0, 400.0, 16.0, 75.0, 10.0)]:
        b, g, tau = d / D, D / (2 * T), t / T
        s = math.sin(math.radians(theta))
        hand = g * tau**1.1 * (1.11 - 3 * (b - 0.52) ** 2) * s**1.6
        if alpha < 12:
            hand *= 1 - (0.83 * b - 0.56 * b**2 - 0.02) * g**0.23 * math.exp(
                -0.21 * g ** (-1.16) * alpha**2.5)
        crown = g**0.2 * tau * (2.65 + 5 * (b - 0.65) ** 2) + tau * b * (0.25 * alpha - 3) * s
        assert hand > crown  # saddle governs, so the library's chord SCF is the saddle
        assert _rel(efthymiou_chord_saddle_axial_scf(b, g, tau, theta, alpha), hand) <= REL
        lib = efthymiou_ty_axial(TubularJointGeometry(D=D, T=T, d=d, t=t, theta=theta,
                                                      L=alpha * D / 2)).scf_chord
        assert abs(lib - hand) <= 0.5e-3  # rounded to 3 decimals


# ---------------------------------------------------------- soil resistance
CLAY_CASES = [(5.0, 80.0, 0.6, 10.0, 5.0), (60.0, 40.0, 2.0, 60.0, 7.5),
              (300.0, 800.0, 3.0, 120.0, 10.0), (25.0, 25.0, 1.2, 30.0, 6.0)]


def test_soil_resistance_members_agree():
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

    def alpha_f(su, sv):
        psi = su / sv
        return min(0.5 * psi ** (-0.5 if psi <= 1 else -0.25), 1.0) * su

    for su, sv, D, L, gamma in CLAY_CASES:
        f = alpha_f(su, sv)
        closed = alpha_method_capacity(D, L, su, sv, tip_condition="closed")
        unit = {
            "skin_friction_clay": piles.skin_friction_clay(su, sv).unit_friction_kpa,
            "alpha_method_capacity": closed.unit_skin_friction_kpa,
            "multilayer": alpha_method_capacity_multilayer(
                D, [(L, su, sv)], tip_condition="closed").unit_skin_friction_kpa,
        }
        for name, value in unit.items():
            assert _rel(value, f) <= REL, name
        step = L / 200
        layers = [(step, su, gamma * step * (i + 0.5)) for i in range(200)]
        shaft = math.pi * D * math.fsum(alpha_f(su, s) * h for h, _, s in layers)
        cc = crosscheck.axial_clay(diameter_m=D, length_m=L, su_kpa=su,
                                   effective_unit_weight_kn_m3=gamma, library="digitalmodel")
        assert _rel(cc.shaft_kn, shaft) <= REL
        assert _rel(alpha_method_capacity_multilayer(
            D, layers, tip_condition="closed").skin_friction_kn, shaft) <= REL
        base = 9.0 * su * math.pi * D**2 / 4
        suction = anchors.suction_anchor_capacity(D, L, su, alpha=0.65, nc=9.0)
        bases = {
            "end_bearing_clay": piles.end_bearing_clay(su).unit_bearing_kpa * math.pi * D**2 / 4,
            "alpha_method_capacity": closed.end_bearing_kn,
            "crosscheck": cc.base_kn,
            "suction anchor plug": suction.plug_uplift_capacity_kn - 0.65 * su * math.pi * D * L,
        }
        for name, value in bases.items():
            assert _rel(value, base) <= REL, name

    for sv, k, delta, flim in [(5.0, 0.8, 25.0, 67.0), (150.0, 1.0, 30.0, 96.0), (600.0, 0.6, 20.0, 50.0)]:
        beta = k * math.tan(math.radians(delta))
        ref = min(beta * sv, flim)
        params = piles.SandDesignParameters(beta, flim, 20.0, 5000.0, "test")
        assert _rel(piles.skin_friction_sand(sv, params).unit_friction_kpa, ref) <= REL
        assert _rel(capped_sand_friction(sv, delta, k, flim), ref) <= REL

    for phi, B, gamma in [(15.0, 4.0, 6.0), (30.0, 10.0, 9.0), (45.0, 20.0, 11.0)]:
        p = math.radians(phi)
        nq = math.exp(math.pi * math.tan(p)) * math.tan(math.pi / 4 + p / 2) ** 2
        ng = 1.5 * (nq - 1) * math.tan(p)
        _, nq_m, ng_m = mudmat.bearing_capacity_factors(phi)
        q0 = spudcan.sand_resistance_kpa(B, 0.0, gamma, phi)
        q1 = spudcan.sand_resistance_kpa(B, B, gamma, phi)
        assert _rel(nq_m, nq) <= REL and _rel(ng_m, ng) <= REL
        assert _rel(q0 / (0.3 * gamma * B), ng) <= REL
        assert _rel((q1 - q0) / (1.2 * gamma * B * 1.1), nq) <= REL

    for w, mu in [(100.0, 0.2), (2500.0, 0.6), (20000.0, 1.2)]:
        cfg = {"pipeline": {"pipe_properties": [],
                            "system_properties": {"mass": {"water": {"with_internal_fluid": w}}},
                            "soil": {"submerged_load_basis": "weight_per_length",
                                     "friction_coefficient": mu,
                                     "axial_breakout_friction_coeff": mu,
                                     "lateral_breakout_friction_coeff": mu}}}
        ref = friction_force_per_length(w, mu)
        assert _rel(ref, mu * w) <= REL
        for cls in (CommonBucklingCaculations, LateralBuckling, UpheavalBuckling):
            out = cls.get_friction_force(None, cfg)
            assert _rel(out["axial"], ref) <= REL and _rel(out["lateral"], ref) <= REL
            assert "submerged_load_basis" in inspect.getdoc(cls.get_friction_force)
        assert _rel(1.0e5 / minimum_route_radius(1.0e5, mu, w), ref) <= REL


# ------------------------------------------------------------ vessel motion
SDOF_CASES = [(1.0e5, 0.0, 1.0e4), (5.0e7, 2.5e7, 4.0e6), (3.0e8, 4.5e8, 3.0e4)]


def test_vessel_motion_members_agree_and_state_gravity():
    from digitalmodel.data_systems.data_procurement.vessel.client import VesselClient
    from digitalmodel.hydrodynamics.capytaine import screening
    from digitalmodel.hydrodynamics.diffraction.long_wave_limits import dynamic_amplification
    from digitalmodel.hydrodynamics.diffraction.roll_damping import CriticalDampingBasis
    from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
        encounter_frequency,
    )
    from digitalmodel.naval_architecture import seakeeping as sk
    from digitalmodel.orcaflex.installation_analysis import DAFInput
    from digitalmodel.solvers.openfoam.validation.floating_body import hydrostatic_heave_period
    from digitalmodel.solvers.orcaflex.mooring_analysis.comprehensive_analysis.stiffness import (
        StiffnessAnalyzer,
    )
    from digitalmodel.solvers.orcaflex.mooring_analysis.natural_periods import natural_period

    for m, a, k in SDOF_CASES:
        ref = 2 * math.pi * math.sqrt((m + a) / k)
        values = {
            "natural_period": natural_period(m, a, k),
            "hydrostatic_heave_period": hydrostatic_heave_period(m, k, a),
            "CriticalDampingBasis": CriticalDampingBasis(k, m, a).natural_period,
            "DAFInput": DAFInput(lifted_mass_kg=m, added_mass_factor=a / m,
                                 sling_stiffness_kN_per_m=k / 1000).natural_period,
            "StiffnessAnalyzer": StiffnessAnalyzer().estimate_natural_periods(
                np.diag([k / 1000] * 3), m / 1000, (a / 1000,) * 3)["heave"],
        }
        for name, value in values.items():
            assert _rel(value, ref) <= REL, name
        capy = screening.natural_period(np.array([0.01, 1e5]), np.array([a, a]), m, k)
        assert _rel(capy, ref) <= 1e-6  # stated fixed-point tolerance

    # Seakeeping and the vessel client fix g = 9.81 (now stated): T is 0.0171 % shorter.
    disp, awp = 50_000.0, 9000.0
    exact = natural_period(disp * 1000, 0.0, 1025.0 * G0 * awp)
    heave = sk.natural_heave_period(disp, awp)
    assert _rel(heave, natural_period(disp * 1000, 0.0, 1025.0 * 9.81 * awp)) <= REL
    assert heave / exact - 1 == pytest.approx(math.sqrt(G0 / 9.81) - 1, abs=1e-12)
    assert heave / exact - 1 == pytest.approx(-1.708e-4, abs=1e-7)
    L, B, Td, gm, gml = 200.0, 32.0, 12.0, 2.0, 250.0
    hydro = {"gm_metacentric_height": gm, "gml_longitudinal_metacentric_height": gml,
             "radii_of_gyration": {"roll": 0.38 * B, "pitch": 0.25 * L, "yaw": 0.25 * L}}
    client = VesselClient.calculate_natural_periods(None, {"draft": Td}, hydro, Td)
    roll_ref = 2 * math.pi * 0.38 * B / math.sqrt(9.81 * gm)
    pitch_ref = 2 * math.pi * 0.25 * L / math.sqrt(9.81 * gml)
    assert _rel(sk.natural_roll_period(B, gm, kxx_m=0.38 * B), roll_ref) <= REL
    assert _rel(client["roll"], roll_ref) <= REL
    assert _rel(sk.natural_pitch_period(L, gml, 1.0, kyy_m=0.25 * L), pitch_ref) <= REL
    assert _rel(client["pitch"], pitch_ref) <= REL
    # Client heave: stated box form with A33 = M.
    box_m = 1025.0 * L * B * Td
    assert _rel(client["heave"], natural_period(box_m, box_m, 1025.0 * 9.81 * L * B)) <= REL
    for fn in (sk.natural_heave_period, sk.natural_roll_period, sk.natural_pitch_period,
               VesselClient.calculate_natural_periods):
        assert "9.81" in inspect.getdoc(fn), fn.__name__

    for w, u, mu in [(0.5, 5.0, 180.0), (1.2, 0.0, 90.0), (2.0, 12.0, 30.0)]:
        ref = sk.encounter_frequency(w, u, mu)
        fs = encounter_frequency(np.array([w]), u, np.array([math.radians(mu)]))[0, 0]
        assert _rel(fs, ref) <= REL or abs(fs - ref) <= 1e-12

    for w, wn in [(0.3, 1.0), (2.5, 0.8), (1.0, 2.0)]:
        ref = 1 / abs(1 - (w / wn) ** 2)
        assert _rel(dynamic_amplification(w, wn), ref) <= REL
        assert _rel(sk.simple_heave_rao(w, wn, 0.0), ref) <= REL


# ------------------------------------------------------------ heat transfer
HEAT_CASES = [  # ri, r1, r2 m; k steel, k insulation; hi, ho W/m2K; L m
    (0.1, 0.112, 0.162, 45.0, 0.17, 1000.0, 300.0, 12.0),
    (0.05, 0.058, 0.068, 50.0, 0.02, 50.0, 5.0, 1.0),
    (0.6, 0.65, 0.77, 40.0, 0.3, 5000.0, 1500.0, 100.0),
]


def test_heat_transfer_members_agree():
    from digitalmodel.alt_fuel_ship_sizing.lh2_fuel_chain import TankParameters
    from digitalmodel.thermal import lumped_network as ln

    for ri, r1, r2, ks, kins, hi, ho, L in HEAT_CASES:
        assert _rel(ln.cylinder_resistance(ri, r1, ks, L),
                    math.log(r1 / ri) / (2 * math.pi * ks * L)) <= REL
        ao = 2 * math.pi * r2
        u_hand = 1 / (ao * (1 / (hi * 2 * math.pi * ri) + math.log(r1 / ri) / (2 * math.pi * ks)
                            + math.log(r2 / r1) / (2 * math.pi * kins) + 1 / (ho * ao)))
        r_tot = ln.series_resistance(
            ln.plane_wall_resistance(1.0, hi, 2 * math.pi * ri * L),
            ln.cylinder_resistance(ri, r1, ks, L),
            ln.cylinder_resistance(r1, r2, kins, L),
            ln.plane_wall_resistance(1.0, ho, ao * L),
        )
        assert _rel(1 / (r_tot * ao * L), u_hand) <= REL

    for re, pr, k, dh in [(1e4, 0.7, 0.026, 0.05), (2e5, 7.0, 0.6, 0.3), (1e6, 150.0, 0.13, 1.0)]:
        db_h = ln.dittus_boelter(re, pr, k, dh, 20 * dh, fluid_mode="heating").h_w_m2k
        db_c = ln.dittus_boelter(re, pr, k, dh, 20 * dh, fluid_mode="cooling").h_w_m2k
        assert _rel(db_h, 0.023 * re**0.8 * pr**0.4 * k / dh) <= REL
        assert _rel(db_c, 0.023 * re**0.8 * pr**0.3 * k / dh) <= REL
        f8 = (0.790 * math.log(re) - 1.64) ** -2 / 8
        nu = f8 * (re - 1000) * pr / (1 + 12.7 * math.sqrt(f8) * (pr ** (2 / 3) - 1))
        gn = ln.gnielinski(re, pr, k, dh, 20 * dh).h_w_m2k
        assert _rel(gn, nu * k / dh) <= REL
        # Different correlations, both stated: Dittus-Boelter is -30.8 % to +7.9 %
        # of Gnielinski over the audit cases.
        assert -0.31 < db_h / gn - 1 < 0.08
    assert _rel(ln.flat_plate_laminar(1e5, 0.7, 0.026, 2.0).h_w_m2k,
                0.664 * math.sqrt(1e5) * 0.7 ** (1 / 3) * 0.026 / 2.0) <= REL
    assert _rel(ln.flat_plate_turbulent(1e7, 0.7, 0.026, 2.0).h_w_m2k,
                (0.037 * 1e7**0.8 - 871) * 0.7 ** (1 / 3) * 0.026 / 2.0) <= REL

    for u, area, t_amb, t_st in [(0.05, 1200.0, 293.15, 20.3), (1.5, 50.0, 310.0, 240.0)]:
        q = TankParameters(u_value_w_per_m2_k=u, ambient_temperature_k=t_amb).heat_flux_w_per_m2(t_st) * area
        assert _rel(q, u * area * (t_amb - t_st)) <= REL
        assert _rel(ln.node_temperature(t_st, q, 1 / (u * area)), t_amb) <= REL
