"""One test per duplicated calculation: drag, dispersion, catenary, anode design.

Each test runs every member of its group on the same inline cases and asserts
that members of the same variant agree (1e-9 relative, or the member's stated
solver tolerance or output rounding). Members of a different variant or with a
fixed constant must state it in their docstring. Audit and inventory:
``scripts/audits/duplicate_engines/hydro_mooring_cp.py``.
"""

from __future__ import annotations

import inspect
import math
from types import SimpleNamespace

import numpy as np
import pytest

REL = 1e-9
G0 = 9.80665


def _rel(value: float, ref: float) -> float:
    return abs(value - ref) / abs(ref)


# --------------------------------------------------------------------- drag
DRAG_CASES = [  # rho kg/m3, Cd, D m, u m/s (signed)
    (1025.0, 1.2, 0.5, 1.5),
    (1020.0, 0.7, 0.05, -0.3),
    (1030.0, 2.0, 10.0, 2.9),
    (1025.0, 1.05, 1.2, -2.2),
    (1027.5, 0.9, 3.4, 0.05),
]


def test_drag_force_members_agree():
    from digitalmodel.current_loads.loads import drag_per_metre
    from digitalmodel.drilling_riser import envelope as env
    from digitalmodel.drilling_riser.operations_envelope import RiserModel
    from digitalmodel.hydrodynamics.berth_mooring import drag_load
    from digitalmodel.marine_operations.towing.drift_force import Flow
    from digitalmodel.structural.parachute.parachute_drag import calculate_drag_force
    from digitalmodel.subsea.on_bottom_stability import e305_simplified, simplified
    from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
        hydrodynamic_force_per_meter,
    )
    from digitalmodel.wave_loads.loads import line_load

    class _Wave:
        def __init__(self, u):
            self.u = u

        def kinematics(self, theta, z):
            z = np.asarray(z, float)
            return np.full_like(z, self.u), np.zeros_like(z)

    ft = 0.3048
    for rho, cd, d, u in DRAG_CASES:
        ref = hydrodynamic_force_per_meter(rho, d, u, 0.0, cd, 0.0)
        assert _rel(ref, 0.5 * rho * cd * d * u * abs(u)) <= REL
        signed = {
            "hydrodynamic_loads": simplified.hydrodynamic_loads(
                d, u, 0.0, rho, cd, 0.0, 0.0
            ).drag_n_per_m,
            "line_load": float(
                line_load(_Wave(u), 0.0, [-1.0], d, cd, 0.0, rho=rho)[0]
            ),
            "e305 _phase_demand": e305_simplified._phase_demand(
                SimpleNamespace(
                    wave_velocity_m_s=0.0,
                    R=1.0,
                    current_m_s=u,
                    duplicate_current=False,
                    reduction_application="wave_only",
                    period_s=10.0,
                    cd=cd,
                    cm=0.0,
                    cl=0.0,
                    mu=1.0,
                    Fw=1.0,
                ),
                0.0,
                d,
                rho,
            )[2],
            "RiserModel._unit_drag": RiserModel._unit_drag(
                SimpleNamespace(
                    current=SimpleNamespace(ratio=lambda depth, u=u: u),
                    string=SimpleNamespace(
                        waterline_z_m=0.0, seawater_density_kg_m3=rho
                    ),
                ),
                SimpleNamespace(drag_coefficient=cd, drag_diameter_m=d),
                -1.0,
            ),
            "berth drag_load (A = D x 1 m)": drag_load(
                dict(
                    density_kg_m3=rho,
                    area_m2=d,
                    coefficient=cd,
                    velocity_m_s=[u, 0.0],
                    application_m=[0.0, 0.0],
                )
            )[0],
            "Flow.drag_n (A = D x 1 m)": Flow((u, 0.0), d, cd).drag_n((0.0, 0.0), rho)[
                0
            ],
        }
        magnitude = {
            "drag_force_per_meter": simplified.drag_force_per_meter(u, d, rho, cd),
            "drag_per_metre": drag_per_metre(abs(u), d, cd, rho),
            # US units: A = D x 1 m as a circle, rho in slug/ft3, speed in mph; force in N.
            "parachute calculate_drag_force": calculate_drag_force(
                abs(u) / ft * 3600.0 / 5280.0,
                2.0 * math.sqrt(d / ft**2 / math.pi),
                cd,
                1.0,
                rho * ft**3 / (0.45359237 * G0 / ft),
            ).force_n,
        }
        for name, value in signed.items():
            assert _rel(value, ref) <= REL, name
        for name, value in magnitude.items():
            assert _rel(value, abs(ref)) <= REL, name
        # Fixed-coefficient member: rho 1025 and Cd 1.2 are module constants and stated.
        fixed = env.CurrentProfile(surface_speed_mps=abs(u)).drag_load_n_per_m(d)
        assert _rel(fixed, 0.5 * 1025.0 * 1.2 * d * u * u) <= REL
    # The envelope's fixed rho and Cd are not stated in its docstring; editing
    # envelope.py changes the operability atlas fingerprint, so this is listed
    # as open in the audit note.


# --------------------------------------------------------------- dispersion
DISPERSION_CASES = [
    (3.0, 5.0),
    (8.0, 20.0),
    (12.0, 150.0),
    (20.0, 30.0),
    (15.5, 3000.0),
    (6.0, 1000.0),
]


def test_linear_dispersion_members_agree_and_state_gravity():
    from digitalmodel.hydrodynamics.capytaine.screening import finite_depth_wave_number
    from digitalmodel.hydrodynamics.diffraction.analytical_cylinder import wavenumbers
    from digitalmodel.hydrodynamics.diffraction.long_wave_limits import wavenumber
    from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
        wave_number as fs,
    )
    from digitalmodel.hydrodynamics.planing_hull.solver import PlaningMotionSolver
    from digitalmodel.motion_forecast.reconstruct import wavenumber as mf
    from digitalmodel.solvers.openfoam import wave_models
    from digitalmodel.solvers.openfoam.validation import wave_tank
    from digitalmodel.subsea.pipeline.free_span.wave_velocity import solve_dispersion
    from digitalmodel.wave_loads.theory import wave_number as wl
    from digitalmodel.wind_energy.waves import wave_number as we

    for period, depth in DISPERSION_CASES:
        omega = 2.0 * math.pi / period
        ref = wavenumber(omega, depth, G0)
        assert abs(G0 * ref * math.tanh(ref * depth) - omega**2) <= 1e-13 * omega**2
        same_g = {
            "forward_speed": float(fs(np.array([omega]), depth, g=G0)[0]),
            "capytaine": finite_depth_wave_number(period, depth, G0),
            "analytical_cylinder": wavenumbers(omega, depth, 0, G0)[0],
            "free_span": float(solve_dispersion(np.array([omega]), depth)[0]),
            "wave_loads": wl(period, depth),
            "wind_energy": we(period, depth),
        }
        for name, value in same_g.items():
            assert _rel(value, ref) <= REL, name
        # Bisection with |f| <= 1e-10 omega^2: k within its stated tolerance.
        assert _rel(mf(omega, depth), ref) <= 1e-9
        # OpenFOAM helpers use the case gravity 9.81: same relation at g = 9.81.
        ref_981 = wavenumber(omega, depth, 9.81)
        assert _rel(wave_tank.dispersion_wavenumber(period, depth), ref_981) <= REL
        assert _rel(wave_models._solve_dispersion(omega, depth), ref_981) <= REL
        assert _rel(float(fs(np.array([omega]), depth)[0]), ref_981) <= REL
        # Deep-water variant k = omega^2 / g, ratio tanh(kh) to the finite-depth root.
        deep = PlaningMotionSolver._wave_number(omega)
        assert _rel(deep, omega**2 / 9.81) <= REL
        assert (
            _rel(wavenumber(omega, math.inf, G0) / math.tanh(ref * depth), ref) <= REL
        )
    stated = {
        solve_dispersion: "9.80665",
        wl: "9.80665",
        we: "9.80665",
        mf: "9.80665",
        wave_tank.dispersion_wavenumber: "9.81",
        wave_models._solve_dispersion: "9.81",
        fs: "9.81",
        PlaningMotionSolver._wave_number: "9.81",
    }
    for fn, gravity in stated.items():
        doc = inspect.getdoc(fn) or ""
        assert gravity in doc, fn.__qualname__
    assert "fixed-point" not in inspect.getdoc(wave_tank.dispersion_wavenumber)
    assert "Deep-water" in inspect.getdoc(PlaningMotionSolver._wave_number)


# ----------------------------------------------------------------- catenary
TOUCHDOWN_CASES = [  # H N, w N/m, height m
    (1.2e6, 1500.0, 1000.0),
    (2.0e5, 400.0, 80.0),
    (8.0e6, 2900.0, 2400.0),
    (5.0e4, 250.0, 150.0),
    (3.0e6, 900.0, 300.0),
]


@pytest.mark.filterwarnings("ignore::RuntimeWarning")
def test_catenary_members_agree():
    from digitalmodel.floating_wind.fowt_static_checks import catenary_endpoint
    from digitalmodel.floating_wind.fowt_static_checks import (
        solve_catenary as fowt_solve,
    )
    from digitalmodel.installation.pipelay.screening import lay_geometry
    from digitalmodel.marine_operations.towing.towline_analysis import solve_towline
    from digitalmodel.marine_ops.marine_analysis.catenary import adapter, simplified
    from digitalmodel.marine_ops.marine_analysis.catenary.solver import (
        CatenaryInput,
        CatenarySolver,
    )
    from digitalmodel.mooring_analysis_workflow import catenary_screen
    from digitalmodel.orcaflex.mooring_design import solve_catenary as ofx_solve
    from digitalmodel.subsea.catenary_riser.legacy import catenaryMethods
    from digitalmodel.subsea.catenary_riser.legacy.catenary_equation import (
        CatenaryCalculator,
    )
    from digitalmodel.subsea.catenary_riser.simple_catenary import (
        SimpleCatenaryAnalyzer,
    )
    from digitalmodel.subsea.flexcom_tools.scr_model_creator import _geometry
    from digitalmodel.subsea.jumper_tools.jumper_catenary_config import (
        calculate_catenary_config,
    )
    from digitalmodel.subsea.mooring_analysis.catenary import CatenaryAnalyzer
    from digitalmodel.subsea.mooring_analysis.models import (
        LineType,
        MooringLineProperties,
    )
    from digitalmodel.subsea.riser.free_standing_riser import jumper_catenary

    long_line = 1.0e6
    riser = SimpleNamespace(name="t", length=long_line)
    for H, w, z in TOUCHDOWN_CASES:
        a = H / w
        s_ref = math.sqrt(z * (z + 2 * a))
        x_ref = 2 * a * math.asinh(math.sqrt(z / (2 * a)))
        t_ref = H + w * z
        F = t_ref
        ref = SimpleCatenaryAnalyzer()._solve_catenary_from_H(riser, H, z, w)
        screen = catenary_screen(H / 1e3, w / 1e3, z, long_line)
        line = MooringLineProperties(
            LineType.CHAIN, long_line, 100.0, 1e4, w / 9.81, 1e6
        )
        moor = CatenaryAnalyzer(z).solve_catenary(line, H / 1e3)
        cfg = calculate_catenary_config(H, w, z, long_line)
        lay = lay_geometry(
            method="J-Lay",
            outer_diameter_m=0.5,
            suspended_height_m=z,
            submerged_weight_n_per_m=w,
            horizontal_tension_n=H,
        )
        scr = _geometry(
            SimpleNamespace(horizontal_tension_n=H, submerged_weight_n_m=w, height_m=z)
        )
        calc = CatenaryCalculator().calculate(dict(F=F, w=w, d=z))
        adapt = adapter.catenaryEquation(dict(F=F, w=w, d=z, q=None, X=None))
        legacy = catenaryMethods.catenaryEquation(dict(F=F, w=w, d=z))
        simp = simplified.SimplifiedCatenarySolver().solve_from_force(F, w, z)
        fx, fz = catenary_endpoint(H, w * s_ref, long_line, w, 1e30)
        tops = [
            ref.top_tension,
            screen["top_tension_kn"] * 1e3,
            moor.fairlead_tension * 1e3,
            cfg.top_tension_n,
            lay.top_tension_n,
            scr["top_tension_n"],
        ]
        lengths = [
            ref.arc_length,
            screen["suspended_length_m"],
            moor.arc_length,
            cfg.suspended_length_m,
            lay.suspended_length_m,
            scr["suspended_length_m"],
            calc["S"],
            adapt["S"],
            legacy["S"],
            simp.arc_length,
        ]
        spans = [
            ref.horizontal_offset,
            screen["anchor_radius_m"] - screen["grounded_length_m"],
            moor.horizontal_distance,
            cfg.suspended_span_m,
            lay.touchdown_offset_m,
            scr["horizontal_span_m"],
            calc["X"],
            adapt["X"],
            legacy["X"],
            simp.horizontal_distance,
            fx - (long_line - s_ref),
        ]
        assert all(_rel(v, t_ref) <= REL for v in tops)
        assert all(_rel(v, s_ref) <= REL for v in lengths)
        assert all(_rel(v, x_ref) <= REL for v in spans)
        assert _rel(fz, z) <= REL
        # orcaflex.mooring_design rounds its outputs to 0.01 kN and 0.01 m.
        ofx = ofx_solve(z, long_line, w, 0.0, t_ref / 1e3)
        assert abs(ofx.top_tension * 1e3 - t_ref) <= 5.0 + 1e-6
        assert abs(ofx.suspended_length - s_ref) <= 0.005 + 1e-9
    # Angle route (q from vertical) and forces route: same touchdown catenary.
    for q, d in [(8.0, 200.0), (15.0, 1500.0), (22.0, 2400.0)]:
        a = d * math.sin(math.radians(q)) / (1 - math.sin(math.radians(q)))
        s_ref, x_ref = (
            math.sqrt(d * (d + 2 * a)),
            2 * a * math.asinh(math.sqrt(d / (2 * a))),
        )
        calc = CatenaryCalculator().calculate(dict(q=q, d=d))
        adapt = adapter.catenaryEquation(dict(q=q, d=d, F=None, w=None, X=None))
        simp = simplified.SimplifiedCatenarySolver().solve_from_angle(q, d)
        for S, X, R in (
            (calc["S"], calc["X"], calc["BendRadius"]),
            (adapt["S"], adapt["X"], adapt["BendRadius"]),
            (simp.arc_length, simp.horizontal_distance, simp.bend_radius),
        ):
            assert _rel(S, s_ref) <= REL and _rel(X, x_ref) <= REL and _rel(R, a) <= REL
        w = 800.0
        legacy = catenaryMethods.catenaryForces(
            dict(weightPerUnitLength=w, S=s_ref, q=q)
        )
        adapt_f = adapter.catenaryForces(dict(weightPerUnitLength=w, S=s_ref, q=q))
        fv, f, fh = simplified.SimplifiedCatenarySolver().calculate_forces(
            w, s_ref, 90.0 - q
        )
        for res in (legacy, adapt_f, dict(Fv=fv, F=f, Fh=fh)):
            assert _rel(res["Fh"], w * a) <= REL and _rel(res["F"], w * (a + d)) <= REL
    # Two-point suspended line generated from a known catenary (anchor at/after the vertex).
    for a, w, u0, u1 in [
        (400.0, 1200.0, 0.0, 1.5),
        (1500.0, 300.0, 0.4, 1.1),
        (90.0, 2500.0, 0.7, 2.6),
    ]:
        X, Z, L = (
            a * (u1 - u0),
            a * (math.cosh(u1) - math.cosh(u0)),
            a * (math.sinh(u1) - math.sinh(u0)),
        )
        assert _rel(jumper_catenary(X, Z, L, w).a_m * w, a * w) <= REL
        assert (
            _rel(fowt_solve(X, Z, L, w, 1e30, guess=(1.1 * a * w, w * L))[0], a * w)
            <= REL
        )
        solver = CatenarySolver().solve(CatenaryInput(L, X, Z, w, math.inf))
        assert _rel(solver.horizontal_tension, a * w) <= 1e-6  # stated tolerance 1e-6
        assert (
            _rel(
                solve_towline(
                    length_m=L, weight_n_m=w, rise_m=Z, horizontal_pull_n=a * w
                ).span_m,
                X,
            )
            <= REL
        )
    assert "Elastic catenary" in inspect.getdoc(catenary_endpoint)


# ------------------------------------------------------------------- anode
MASS_CASES = [  # I A, T yr, u, epsilon Ah/kg, m kg
    (12.0, 25.0, 0.8, 2000.0, 150.0),
    (250.0, 30.0, 0.9, 2000.0, 320.0),
    (3.5, 15.0, 0.85, 780.0, 60.0),
    (480.0, 40.0, 0.75, 780.0, 400.0),
]
STANDOFF_CASES = [
    (0.30, 2.0, 0.08),
    (0.25, 1.0, 0.2),
    (0.20, 0.5, 0.25),
    (0.35, 3.0, 0.1),
]  # rho, L, r


def test_anode_design_members_agree():
    from digitalmodel.cathodic_protection import _kernels as kernel
    from digitalmodel.cathodic_protection import (
        anode_sizing,
        api_rp_1632,
        dnv_rp_b401,
        iccp_design,
        iso_15589_2,
    )
    from digitalmodel.cathodic_protection.anode_sizing import AnodeType
    from digitalmodel.infrastructure.base_solvers.hydrodynamics import (
        cp_DNV_RP_B401_2021 as b21,
    )
    from digitalmodel.infrastructure.base_solvers.hydrodynamics import (
        cp_sacrificial_anode_b401 as sac,
    )
    from digitalmodel.infrastructure.base_solvers.hydrodynamics.cathodic_protection import (
        CathodicProtection,
    )

    cp = CathodicProtection()
    for current, life, u, eps, m in MASS_CASES:
        ref = current * life * 8760.0 / (u * eps)
        assert _rel(kernel.anode_mass(current, life, eps, u), ref) <= REL
        exact = [
            dnv_rp_b401.anode_mass_requirement(current, life, eps, u, edition="2021"),
            iso_15589_2.anode_mass_requirement(current, life, eps, u),
            anode_sizing.calculate_anode_mass(current, life, u, eps),
            sac.net_anode_mass(I_c=current, T=life, u=u, epsilon=eps),
        ]
        assert all(_rel(v, ref) <= REL for v in exact)
        abs_req = cp._abs_anode_mass_requirements(
            {
                "anode": {
                    "anode_Utilisation_factor": u,
                    "physical_properties": {"net_weight": m},
                }
            },
            {"totals": {"mean": current}},
            eps,
            life,
        )
        assert abs(abs_req["total_mass_kg"] - ref) <= 5e-7  # rounded to 1e-6 kg
        mat = "zinc" if eps == 780.0 else "aluminium"
        ships = cp.get_anodes_required(
            {
                "inputs": {
                    "design_data": {"design_life": life},
                    "current_demand": {"mean_current": current},
                    "anode": {
                        "material": mat,
                        "single_anode_weight": m,
                        "max_current_output": 1e9,
                        "utilization_factor": u,
                    },
                    "environment": {"temperature": 20},
                }
            }
        )["results"]["anode_sizing"]
        assert (
            abs(ships["total_weight_required_kg"] - ref) <= 5e-3
        )  # rounded to 0.01 kg
        b21_req = b21._b401_anode_requirements(
            {
                "design_data": {"design_life": life, "edition": "2021"},
                "anode": {
                    "material": "zinc" if eps == 780.0 else "aluminium",
                    "type": "stand_off",
                    "individual_anode_mass_kg": m,
                    "utilization_factor": u,
                },
            },
            {"total_mean_A": current},
        )
        b21_ref = (
            current * life * 8760.0 / (u * b21_req["electrochemical_capacity_Ah_kg"])
        )
        assert abs(b21_req["total_mass_kg"] - b21_ref) <= 5e-3  # rounded to 0.01 kg
        n = math.ceil(ref / m)
        counts = [
            kernel.anode_count(ref, m),
            dnv_rp_b401.number_of_anodes(ref, m, edition="2021"),
            sac.anode_count(m_net=ref, m_anode=m),
            abs_req["anode_count"],
            ships["anodes_by_weight"],
        ]
        assert counts == [n] * len(counts)
        assert b21_req["anode_count"] == math.ceil(b21_ref / m)
    for rho, L, r in STANDOFF_CASES:
        ref = kernel.slender_standoff(rho, L, r)
        same = [
            dnv_rp_b401.anode_resistance_slender_standoff(rho, L, r, edition="2021"),
            iso_15589_2.anode_resistance(rho, L, r),
            anode_sizing.calculate_anode_resistance(AnodeType.STAND_OFF, L, r, rho),
            b21._b401_anode_resistance(
                {
                    "environment": {"seawater_resistivity_ohm_m": rho},
                    "anode": {"type": "stand_off", "length_m": L, "radius_m": r},
                }
            ),
            cp._abs_anode_resistance(
                {
                    "anode": {
                        "geometry": {
                            "type": "slender_offset",
                            "length_m": L,
                            "radius_m": r,
                            "offset_m": 0.35,
                        }
                    }
                },
                rho,
            ),
        ]
        assert all(_rel(v, ref) <= REL for v in same)
        long_form = rho / (2 * math.pi * L) * (math.log(4 * L / r) - 1)
        # Dwight rod (API RP 1632; DoD TP-16) and ABS Ships use the long form for every L/r.
        assert (
            _rel(api_rp_1632.anode_resistance_vertical_rod(rho, L, 2 * r), long_form)
            <= REL
        )
        assert (
            _rel(iccp_design.single_vertical_anode_resistance(rho, L, 2 * r), long_form)
            <= REL
        )
        cfg = {
            "inputs": {
                "environment": {"seawater_resistivity": rho * 100.0},
                "anode": {
                    "type": "slender",
                    "length_cm": L * 100.0,
                    "radius_cm": r * 100.0,
                },
            }
        }
        cp.calculate_anode_resistance(cfg)
        assert (
            abs(cfg["results"]["anode_resistance"]["resistance_ohms"] - long_form)
            <= 5e-7
        )
        if L >= 4 * r:
            assert _rel(long_form, ref) <= REL
        else:
            assert long_form < ref  # short form governs in B401; the long form is lower
    for rho, area in [(0.3, 0.5), (0.25, 2.0)]:
        ref = 0.315 * rho / math.sqrt(area)
        values = [
            kernel.short_flush_or_bracelet(rho, area),
            sac.anode_resistance_bracelet(rho=rho, A=area),
            anode_sizing.calculate_anode_resistance(
                AnodeType.BRACELET, 1.0, 0.5, rho, exposed_area_m2=area
            ),
            b21._b401_anode_resistance(
                {
                    "environment": {"seawater_resistivity_ohm_m": rho},
                    "anode": {"type": "bracelet", "exposed_area_m2": area},
                }
            ),
        ]
        assert all(_rel(v, ref) <= REL for v in values)
    for rho, L, W, H in [(0.3, 1.5, 0.2, 0.1), (0.25, 0.6, 0.3, 0.1)]:
        ref = (
            kernel.long_flush(rho, L, W, H)
            if L >= 4 * max(W, H)
            else kernel.short_flush_or_bracelet(rho, L * W)
        )
        values = [
            sac.anode_resistance_flush(
                rho=rho, L=L, width_m=W, thickness_m=H, exposed_area_m2=L * W
            ),
            anode_sizing.calculate_anode_resistance(
                AnodeType.FLUSH_MOUNT, L, W / 2, rho, W, H, L * W
            ),
            dnv_rp_b401.flush_anode_resistance(
                rho * 100, L / 0.0254, W / 0.0254, H / 0.0254, 1.0, edition="2021"
            ),
        ]
        assert all(_rel(v, ref) <= REL for v in values)
    assert "Dwight" in inspect.getdoc(api_rp_1632.anode_resistance_vertical_rod)
    assert "Dwight" in inspect.getdoc(iccp_design.single_vertical_anode_resistance)
    ships_doc = inspect.getdoc(CathodicProtection.calculate_anode_resistance)
    assert "ABS" in ships_doc and "L >= 4r" in ships_doc
