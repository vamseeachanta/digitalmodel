"""Duplicate-engine audit: drag, linear dispersion, catenary and anode design.

Each group runs its members on the same 50 deterministic cases (fixed seed,
offshore ranges), adapted to a common SI signature, and writes one CSV row per
member and case to
``docs/audits/duplicate-engines-2026-12-20/hydro_mooring_cp.csv``.

``rel_diff`` is ``(value - reference) / |reference|``. The reference is the
named ``reference_member`` evaluated at the same inputs, including any constant
the member fixes internally (gravity, density, drag coefficient, capacity); a
constant difference is reported separately as its own formula row
(``*_own_constant``). Members that round their output carry the half-unit of
that rounding as a bound; iterative members carry their stated convergence
tolerance. The printed table gives the max |rel_diff| per member pair, the
case where it occurs and the bound that applies.

Run: ``uv run python scripts/audits/duplicate_engines/hydro_mooring_cp.py``.
"""

from __future__ import annotations

import csv
import math
import random
import warnings
from collections import defaultdict
from dataclasses import dataclass
from pathlib import Path
from types import SimpleNamespace
from typing import Callable

warnings.simplefilter("ignore")

ROOT = Path(__file__).resolve().parents[3]
OUT = ROOT / "docs" / "audits" / "duplicate-engines-2026-12-20" / "hydro_mooring_cp.csv"
N_CASES = 50
SEED = 20261220
G0 = 9.80665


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
            except (
                Exception
            ) as exc:  # member or its reference refused: recorded, not hidden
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


# ============================================================ 1. drag force
def group_drag() -> None:
    from digitalmodel.current_loads.loads import drag_per_metre
    from digitalmodel.drilling_riser import envelope as env
    from digitalmodel.drilling_riser.operations_envelope import RiserModel
    from digitalmodel.hydrodynamics.berth_mooring import drag_load
    from digitalmodel.marine_operations.towing.drift_force import Flow
    from digitalmodel.structural.parachute import parachute_drag as pd
    from digitalmodel.subsea.on_bottom_stability import e305_simplified, simplified
    from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
        hydrodynamic_force_per_meter,
    )
    from digitalmodel.wave_loads.loads import line_load

    def maker(r):
        u = r.uniform(0.05, 3.0) * r.choice((1.0, -1.0))
        return dict(
            rho=r.uniform(1020.0, 1030.0),
            cd=r.uniform(0.6, 2.0),
            D=loguniform(r, 0.05, 10.0),
            u=u,
        )

    cases = rng_cases(SEED + 1, maker)

    def ref(c):  # 0.5 rho Cd D u|u|, signed
        return hydrodynamic_force_per_meter(c["rho"], c["D"], c["u"], 0.0, c["cd"], 0.0)

    def mag(c):
        return abs(ref(c))

    class _Wave:  # duck-typed linear kinematics for line_load
        def __init__(self, u):
            self.u = u

        def kinematics(self, theta, z):
            import numpy as np

            return np.full_like(np.asarray(z, float), self.u), np.zeros_like(
                np.asarray(z, float)
            )

    def line_load_m(c):
        return float(
            line_load(_Wave(c["u"]), 0.0, [-1.0], c["D"], c["cd"], 0.0, rho=c["rho"])[0]
        )

    def e305_m(c):
        case = SimpleNamespace(
            wave_velocity_m_s=0.0,
            R=1.0,
            current_m_s=c["u"],
            duplicate_current=False,
            reduction_application="wave_only",
            period_s=10.0,
            cd=c["cd"],
            cm=0.0,
            cl=0.0,
            mu=1.0,
            Fw=1.0,
        )
        return e305_simplified._phase_demand(case, 0.0, c["D"], c["rho"])[2]

    def riser_env_m(c):
        return env.CurrentProfile(surface_speed_mps=abs(c["u"])).drag_load_n_per_m(
            c["D"]
        )

    def riser_env_ref(c):
        return (
            0.5
            * env._SEAWATER_DENSITY_KG_M3
            * env._DRAG_COEFFICIENT
            * c["D"]
            * c["u"] ** 2
        )

    def unit_drag_m(c):
        self = SimpleNamespace(
            current=SimpleNamespace(ratio=lambda depth: c["u"]),
            string=SimpleNamespace(waterline_z_m=0.0, seawater_density_kg_m3=c["rho"]),
        )
        joint = SimpleNamespace(drag_coefficient=c["cd"], drag_diameter_m=c["D"])
        return RiserModel._unit_drag(self, joint, -1.0)

    def berth_m(c):
        return drag_load(
            dict(
                density_kg_m3=c["rho"],
                area_m2=c["D"] * 1.0,
                coefficient=c["cd"],
                velocity_m_s=[c["u"], 0.0],
                application_m=[0.0, 0.0],
            )
        )[0]

    def tow_m(c):
        return Flow((c["u"], 0.0), c["D"] * 1.0, c["cd"]).drag_n((0.0, 0.0), c["rho"])[
            0
        ]

    ft = 0.3048  # m per ft; 1 lbf = 0.45359237 kg x 9.80665 m/s2 (NIST SP 811)

    def parachute_m(c):
        # A = D x 1 m expressed as a circle; rho kg/m3 -> slug/ft3; u m/s -> mph; force N.
        area_ft2 = c["D"] * 1.0 / ft**2
        diameter_ft = 2.0 * math.sqrt(area_ft2 / math.pi)
        rho_slug = c["rho"] * ft**3 / (0.45359237 * G0 / ft)
        speed_mph = abs(c["u"]) / ft * 3600.0 / 5280.0
        return pd.calculate_drag_force(
            speed_mph, diameter_ft, c["cd"], 1.0, rho_slug
        ).force_n

    members = [
        Member(
            "subsea/on_bottom_stability/dnv_rp_f109.py:hydrodynamic_force_per_meter",
            ref,
        ),
        Member(
            "subsea/on_bottom_stability/simplified.py:drag_force_per_meter",
            lambda c: simplified.drag_force_per_meter(
                c["u"], c["D"], c["rho"], c["cd"]
            ),
            mag,
            note="returns |F|",
        ),
        Member(
            "subsea/on_bottom_stability/simplified.py:hydrodynamic_loads",
            lambda c: (
                simplified.hydrodynamic_loads(
                    c["D"], c["u"], 0.0, c["rho"], c["cd"], 0.0, 0.0
                ).drag_n_per_m
            ),
        ),
        Member(
            "current_loads/loads.py:drag_per_metre",
            lambda c: drag_per_metre(abs(c["u"]), c["D"], c["cd"], c["rho"]),
            mag,
            note="speed >= 0, returns |F|",
        ),
        Member("wave_loads/loads.py:line_load", line_load_m),
        Member("subsea/on_bottom_stability/e305_simplified.py:_phase_demand", e305_m),
        Member(
            "drilling_riser/envelope.py:CurrentProfile.drag_load_n_per_m",
            riser_env_m,
            riser_env_ref,
            note="fixed rho 1025, Cd 1.2, surface speed",
        ),
        Member(
            "drilling_riser/operations_envelope.py:RiserModel._unit_drag", unit_drag_m
        ),
        Member(
            "hydrodynamics/berth_mooring.py:drag_load",
            berth_m,
            note="area-based, A = D x 1 m",
        ),
        Member(
            "marine_operations/towing/drift_force.py:Flow.drag_n",
            tow_m,
            note="area-based, A = D x 1 m",
        ),
        Member(
            "structural/parachute/parachute_drag.py:calculate_drag_force",
            parachute_m,
            mag,
            note="US units, cx = 1, A = D x 1 m",
        ),
    ]
    run(
        "drag",
        "drag_per_unit_length",
        cases,
        members,
        "subsea/on_bottom_stability/dnv_rp_f109.py:hydrodynamic_force_per_meter",
    )
    # Constant difference of the fixed-coefficient member against the shared formula.
    run(
        "drag",
        "drag_per_unit_length_own_constant",
        cases,
        [
            Member(
                "subsea/on_bottom_stability/dnv_rp_f109.py:hydrodynamic_force_per_meter",
                mag,
            ),
            Member(
                "drilling_riser/envelope.py:CurrentProfile.drag_load_n_per_m",
                riser_env_m,
                note="case rho and Cd replaced by 1025 and 1.2",
            ),
        ],
        "subsea/on_bottom_stability/dnv_rp_f109.py:hydrodynamic_force_per_meter",
    )


# ======================================================= 2. linear dispersion
def group_dispersion() -> None:
    import numpy as np

    from digitalmodel.hydrodynamics.capytaine.screening import finite_depth_wave_number
    from digitalmodel.hydrodynamics.diffraction.analytical_cylinder import wavenumbers
    from digitalmodel.hydrodynamics.diffraction.long_wave_limits import (
        wavenumber as lwl,
    )
    from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
        wave_number as fs,
    )
    from digitalmodel.hydrodynamics.planing_hull.solver import G as PLANING_G
    from digitalmodel.hydrodynamics.planing_hull.solver import PlaningMotionSolver
    from digitalmodel.motion_forecast.reconstruct import wavenumber as mf
    from digitalmodel.solvers.openfoam import wave_models
    from digitalmodel.solvers.openfoam.validation import wave_tank
    from digitalmodel.subsea.pipeline.free_span.wave_velocity import solve_dispersion
    from digitalmodel.wave_loads.theory import wave_number as wl
    from digitalmodel.wind_energy.waves import wave_number as we

    def maker(r):
        return dict(T=r.uniform(3.0, 20.0), h=loguniform(r, 5.0, 3000.0))

    cases = rng_cases(SEED + 2, maker)

    def om(c):
        return 2.0 * math.pi / c["T"]

    def ref_at(g):
        return lambda c: lwl(om(c), c["h"], g)

    fixed_g = {  # member -> (callable, the gravity it fixes)
        "subsea/pipeline/free_span/wave_velocity.py:solve_dispersion": (
            lambda c: float(solve_dispersion(np.array([om(c)]), c["h"])[0]),
            G0,
        ),
        "wave_loads/theory.py:wave_number": (lambda c: wl(c["T"], c["h"]), G0),
        "wind_energy/waves.py:wave_number": (lambda c: we(c["T"], c["h"]), G0),
        "motion_forecast/reconstruct.py:wavenumber": (lambda c: mf(om(c), c["h"]), G0),
        "solvers/openfoam/validation/wave_tank.py:dispersion_wavenumber": (
            lambda c: wave_tank.dispersion_wavenumber(c["T"], c["h"]),
            wave_tank.GRAVITY,
        ),
        "solvers/openfoam/wave_models.py:_solve_dispersion": (
            lambda c: wave_models._solve_dispersion(om(c), c["h"]),
            wave_models._GRAVITY,
        ),
    }
    gravity_arg = {  # member -> callable(c, g)
        "hydrodynamics/diffraction/long_wave_limits.py:wavenumber": lambda c, g: lwl(
            om(c), c["h"], g
        ),
        "hydrodynamics/parametric_hull_analysis/forward_speed.py:wave_number": lambda c, g: (
            float(fs(np.array([om(c)]), c["h"], g=g)[0])
        ),
        "hydrodynamics/capytaine/screening.py:finite_depth_wave_number": lambda c, g: (
            finite_depth_wave_number(c["T"], c["h"], g)
        ),
        "hydrodynamics/diffraction/analytical_cylinder.py:wavenumbers": lambda c, g: (
            wavenumbers(om(c), c["h"], 0, g)[0]
        ),
    }
    tol_note = {
        "subsea/pipeline/free_span/wave_velocity.py:solve_dispersion": "Newton, |dk|/k < 1e-8",
        "hydrodynamics/parametric_hull_analysis/forward_speed.py:wave_number": "Newton, |dk| < 1e-10",
        "motion_forecast/reconstruct.py:wavenumber": "bisection, |f| <= 1e-10 omega^2",
        "solvers/openfoam/wave_models.py:_solve_dispersion": "Newton, |dk| < 1e-8",
    }
    ref_name = "hydrodynamics/diffraction/long_wave_limits.py:wavenumber"
    members = [
        Member(
            n, (lambda f: lambda c: f(c, G0))(f), ref_at(G0), note=tol_note.get(n, "")
        )
        for n, f in gravity_arg.items()
    ]
    members += [
        Member(n, f, ref_at(g), note=f"g = {g}; {tol_note.get(n, '')}".strip("; "))
        for n, (f, g) in fixed_g.items()
    ]
    run("dispersion", "k_finite_depth_matched_g", cases, members, ref_name)
    members = [Member(ref_name, ref_at(G0))]
    members += [Member(n, f, note=f"own g = {g}") for n, (f, g) in fixed_g.items()]
    members += [
        Member(
            "hydrodynamics/parametric_hull_analysis/forward_speed.py:wave_number(default g)",
            lambda c: float(fs(np.array([om(c)]), c["h"])[0]),
            note="default g = 9.81",
        )
    ]
    run("dispersion", "k_finite_depth_own_constant", cases, members, ref_name)
    deep = [
        Member(ref_name + "(depth=inf)", lambda c: lwl(om(c), math.inf, G0)),
        Member(
            "hydrodynamics/parametric_hull_analysis/forward_speed.py:wave_number(depth=inf)",
            lambda c: float(fs(np.array([om(c)]), np.inf, g=G0)[0]),
        ),
        Member(
            "motion_forecast/reconstruct.py:wavenumber(water_depth=None)",
            lambda c: mf(om(c), None),
        ),
        Member(
            "hydrodynamics/planing_hull/solver.py:PlaningMotionSolver._wave_number",
            lambda c: PlaningMotionSolver._wave_number(om(c)),
            lambda c: lwl(om(c), math.inf, PLANING_G),
            note=f"deep water, g = {PLANING_G}",
        ),
    ]
    run("dispersion", "k_deep_water", cases, deep, ref_name + "(depth=inf)")
    # Deep-water variant against the finite-depth solution: ratio tanh(kh) (documented, not a defect).
    run(
        "dispersion",
        "k_deep_vs_finite_depth",
        cases,
        [
            Member(ref_name, ref_at(G0)),
            Member(
                ref_name + "(depth=inf)",
                lambda c: lwl(om(c), math.inf, G0),
                note="deep-water variant; k_deep / k = tanh(kh)",
            ),
        ],
        ref_name,
    )


# ================================================================ 3. catenary
def group_catenary() -> None:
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
    from digitalmodel.subsea.flexcom_tools.scr_model_creator import (
        _geometry as scr_geometry,
    )
    from digitalmodel.subsea.jumper_tools.jumper_catenary_config import (
        calculate_catenary_config,
    )
    from digitalmodel.subsea.mooring_analysis.catenary import CatenaryAnalyzer
    from digitalmodel.subsea.mooring_analysis.models import (
        LineType,
        MooringLineProperties,
    )
    from digitalmodel.subsea.riser.free_standing_riser import jumper_catenary

    # --- touchdown catenary: given H, w, height z (inextensible, frictionless bed)
    def maker(r):
        w = r.uniform(200.0, 3000.0)
        z = r.uniform(50.0, 2500.0)
        a = z * loguniform(r, 0.2, 20.0)
        return dict(H=a * w, w=w, z=z, L=1.0e6)

    cases = rng_cases(SEED + 3, maker)
    simple = SimpleCatenaryAnalyzer()
    riser = SimpleNamespace(name="audit", length=1.0e6)

    def ref_all(c):
        return simple._solve_catenary_from_H(riser, c["H"], c["z"], c["w"])

    def calc_force(c):
        return CatenaryCalculator().calculate(
            dict(F=c["H"] + c["w"] * c["z"], w=c["w"], d=c["z"])
        )

    def adapter_force(c):
        return adapter.catenaryEquation(
            dict(F=c["H"] + c["w"] * c["z"], w=c["w"], d=c["z"], q=None, X=None)
        )

    def legacy_force(c):
        return catenaryMethods.catenaryEquation(
            dict(F=c["H"] + c["w"] * c["z"], w=c["w"], d=c["z"])
        )

    def simp_force(c):
        return simplified.SimplifiedCatenarySolver().solve_from_force(
            c["H"] + c["w"] * c["z"], c["w"], c["z"]
        )

    def simp_dict(c):
        return simplified.solve_catenary_dict(
            dict(F=c["H"] + c["w"] * c["z"], w=c["w"], d=c["z"])
        )

    def analyzer(c):
        line = MooringLineProperties(
            LineType.CHAIN, c["L"], 100.0, 1.0e4, c["w"] / 9.81, 1.0e6
        )
        return CatenaryAnalyzer(c["z"]).solve_catenary(line, c["H"] / 1000.0)

    def ofx(c):
        return ofx_solve(
            c["z"], c["L"], c["w"], 0.0, (c["H"] + c["w"] * c["z"]) / 1000.0
        )

    def jumper_cfg(c):
        return calculate_catenary_config(c["H"], c["w"], c["z"], c["L"])

    def lay(c):
        return lay_geometry(
            method="J-Lay",
            outer_diameter_m=0.5,
            suspended_height_m=c["z"],
            submerged_weight_n_per_m=c["w"],
            horizontal_tension_n=c["H"],
        )

    def scr(c):
        return scr_geometry(
            SimpleNamespace(
                horizontal_tension_n=c["H"],
                submerged_weight_n_m=c["w"],
                height_m=c["z"],
            )
        )

    def screen(c):
        return catenary_screen(c["H"] / 1000.0, c["w"] / 1000.0, c["z"], c["L"])

    def fowt_z(c):
        s = ref_all(c).arc_length
        return catenary_endpoint(c["H"], c["w"] * s, c["L"], c["w"], 1.0e30)

    r2 = lambda c, v: 0.005 * 1000.0  # orcaflex rounds kN to 2 dp  # noqa: E731
    r2m = lambda c, v: 0.005  # noqa: E731
    top = [
        Member(
            "subsea/catenary_riser/simple_catenary.py:SimpleCatenaryAnalyzer._solve_catenary_from_H",
            lambda c: ref_all(c).top_tension,
        ),
        Member(
            "mooring_analysis_workflow.py:catenary_screen",
            lambda c: screen(c)["top_tension_kn"] * 1000.0,
        ),
        Member(
            "subsea/mooring_analysis/catenary.py:CatenaryAnalyzer.solve_catenary",
            lambda c: analyzer(c).fairlead_tension * 1000.0,
        ),
        Member(
            "orcaflex/mooring_design.py:solve_catenary",
            lambda c: ofx(c).top_tension * 1000.0,
            bound=r2,
            note="output rounded to 0.01 kN",
        ),
        Member(
            "subsea/jumper_tools/jumper_catenary_config.py:calculate_catenary_config",
            lambda c: jumper_cfg(c).top_tension_n,
        ),
        Member(
            "installation/pipelay/screening.py:lay_geometry",
            lambda c: lay(c).top_tension_n,
        ),
        Member(
            "subsea/flexcom_tools/scr_model_creator.py:_geometry",
            lambda c: scr(c)["top_tension_n"],
        ),
    ]
    ref = "subsea/catenary_riser/simple_catenary.py:SimpleCatenaryAnalyzer._solve_catenary_from_H"
    run("catenary", "touchdown_top_tension_from_H", cases, top, ref)
    susp = [
        Member(ref, lambda c: ref_all(c).arc_length),
        Member(
            "mooring_analysis_workflow.py:catenary_screen",
            lambda c: screen(c)["suspended_length_m"],
        ),
        Member(
            "subsea/catenary_riser/legacy/catenary_equation.py:CatenaryCalculator._calculate_from_force",
            lambda c: calc_force(c)["S"],
        ),
        Member(
            "marine_ops/marine_analysis/catenary/adapter.py:catenaryEquation",
            lambda c: adapter_force(c)["S"],
        ),
        Member(
            "subsea/catenary_riser/legacy/catenaryMethods.py:catenaryEquation",
            lambda c: legacy_force(c)["S"],
        ),
        Member(
            "marine_ops/marine_analysis/catenary/simplified.py:SimplifiedCatenarySolver.solve_from_force",
            lambda c: simp_force(c).arc_length,
        ),
        Member(
            "marine_ops/marine_analysis/catenary/simplified.py:solve_catenary_dict",
            lambda c: simp_dict(c)["S"],
        ),
        Member(
            "subsea/mooring_analysis/catenary.py:CatenaryAnalyzer.solve_catenary",
            lambda c: analyzer(c).arc_length,
        ),
        Member(
            "orcaflex/mooring_design.py:solve_catenary",
            lambda c: ofx(c).suspended_length,
            bound=r2m,
            note="output rounded to 0.01 m",
        ),
        Member(
            "subsea/jumper_tools/jumper_catenary_config.py:calculate_catenary_config",
            lambda c: jumper_cfg(c).suspended_length_m,
        ),
        Member(
            "installation/pipelay/screening.py:lay_geometry",
            lambda c: lay(c).suspended_length_m,
        ),
        Member(
            "subsea/flexcom_tools/scr_model_creator.py:_geometry",
            lambda c: scr(c)["suspended_length_m"],
        ),
    ]
    run("catenary", "touchdown_suspended_length_from_H", cases, susp, ref)
    span = [
        Member(ref, lambda c: ref_all(c).horizontal_offset),
        Member(
            "mooring_analysis_workflow.py:catenary_screen",
            lambda c: screen(c)["anchor_radius_m"] - screen(c)["grounded_length_m"],
        ),
        Member(
            "subsea/catenary_riser/legacy/catenary_equation.py:CatenaryCalculator._calculate_from_force",
            lambda c: calc_force(c)["X"],
        ),
        Member(
            "marine_ops/marine_analysis/catenary/adapter.py:catenaryEquation",
            lambda c: adapter_force(c)["X"],
        ),
        Member(
            "subsea/catenary_riser/legacy/catenaryMethods.py:catenaryEquation",
            lambda c: legacy_force(c)["X"],
        ),
        Member(
            "marine_ops/marine_analysis/catenary/simplified.py:SimplifiedCatenarySolver.solve_from_force",
            lambda c: simp_force(c).horizontal_distance,
        ),
        Member(
            "subsea/mooring_analysis/catenary.py:CatenaryAnalyzer.solve_catenary",
            lambda c: analyzer(c).horizontal_distance,
        ),
        Member(
            "orcaflex/mooring_design.py:solve_catenary",
            lambda c: ofx(c).anchor_radius - ofx(c).grounded_length,
            bound=lambda c, v: 0.01,
            note="outputs rounded to 0.01 m",
        ),
        Member(
            "subsea/jumper_tools/jumper_catenary_config.py:calculate_catenary_config",
            lambda c: jumper_cfg(c).suspended_span_m,
        ),
        Member(
            "installation/pipelay/screening.py:lay_geometry",
            lambda c: lay(c).touchdown_offset_m,
        ),
        Member(
            "subsea/flexcom_tools/scr_model_creator.py:_geometry",
            lambda c: scr(c)["horizontal_span_m"],
        ),
        Member(
            "floating_wind/fowt_static_checks.py:catenary_endpoint(EA=1e30)",
            lambda c: fowt_z(c)[0] - (c["L"] - ref_all(c).arc_length),
            note="inverse: x from H, V",
        ),
    ]
    run("catenary", "touchdown_horizontal_span_from_H", cases, span, ref)
    run(
        "catenary",
        "touchdown_height_from_H_V",
        cases,
        [
            Member("input:z", lambda c: c["z"]),
            Member(
                "floating_wind/fowt_static_checks.py:catenary_endpoint(EA=1e30)",
                lambda c: fowt_z(c)[1],
                note="inverse: z from H and V = w s",
            ),
        ],
        "input:z",
    )

    # --- angle route: hang-off angle q from vertical and height d
    def amaker(r):
        return dict(q=r.uniform(5.0, 25.0), d=r.uniform(50.0, 2500.0))

    acases = rng_cases(SEED + 4, amaker)

    def calc_angle(c):
        return CatenaryCalculator().calculate(dict(q=c["q"], d=c["d"]))

    def adapter_angle(c):
        return adapter.catenaryEquation(
            dict(q=c["q"], d=c["d"], F=None, w=None, X=None)
        )

    def simp_angle(c):
        return simplified.SimplifiedCatenarySolver().solve_from_angle(c["q"], c["d"])

    def simp_dict_angle(c):
        return simplified.solve_catenary_dict(dict(q=c["q"], d=c["d"]))

    aref = "subsea/catenary_riser/legacy/catenary_equation.py:CatenaryCalculator._calculate_from_angle"
    for key, attr, label in (
        ("S", "arc_length", "suspended_length"),
        ("X", "horizontal_distance", "horizontal_span"),
        ("BendRadius", "bend_radius", "catenary_parameter"),
    ):
        run(
            "catenary",
            f"angle_{label}_from_q_d",
            acases,
            [
                Member(aref, (lambda k: lambda c: calc_angle(c)[k])(key)),
                Member(
                    "marine_ops/marine_analysis/catenary/adapter.py:catenaryEquation(q)",
                    (lambda k: lambda c: adapter_angle(c)[k])(key),
                ),
                Member(
                    "marine_ops/marine_analysis/catenary/simplified.py:SimplifiedCatenarySolver.solve_from_angle",
                    (lambda a: lambda c: getattr(simp_angle(c), a))(attr),
                ),
                Member(
                    "marine_ops/marine_analysis/catenary/simplified.py:solve_catenary_dict(q)",
                    (lambda k: lambda c: simp_dict_angle(c)[k])(key),
                ),
                Member(
                    "touchdown reference at a = d sin q / (1 - sin q)",
                    (lambda k: lambda c: _angle_via_touchdown(simple, riser, c)[k])(
                        key
                    ),
                ),
            ],
            aref,
        )

    # --- forces route: weight, suspended length S, angle q from vertical
    def fmaker(r):
        return dict(
            w=r.uniform(200.0, 3000.0),
            S=r.uniform(100.0, 4000.0),
            q=r.uniform(5.0, 25.0),
        )

    fcases = rng_cases(SEED + 5, fmaker)
    fref = "subsea/catenary_riser/legacy/catenaryMethods.py:catenaryForces"
    for key, idx in (("Fv", 0), ("F", 1), ("Fh", 2)):
        run(
            "catenary",
            f"forces_{key}_from_w_S_q",
            fcases,
            [
                Member(
                    fref,
                    (
                        lambda k: (
                            lambda c: catenaryMethods.catenaryForces(
                                dict(weightPerUnitLength=c["w"], S=c["S"], q=c["q"])
                            )[k]
                        )
                    )(key),
                ),
                Member(
                    "marine_ops/marine_analysis/catenary/adapter.py:catenaryForces",
                    (
                        lambda k: (
                            lambda c: adapter.catenaryForces(
                                dict(weightPerUnitLength=c["w"], S=c["S"], q=c["q"])
                            )[k]
                        )
                    )(key),
                ),
                Member(
                    "marine_ops/marine_analysis/catenary/simplified.py:SimplifiedCatenarySolver.calculate_forces",
                    (
                        lambda i: (
                            lambda c: (
                                simplified.SimplifiedCatenarySolver().calculate_forces(
                                    c["w"], c["S"], 90.0 - c["q"]
                                )[i]
                            )
                        )
                    )(idx),
                    note="angle from horizontal = 90 - q",
                ),
            ],
            fref,
        )

    # --- two-point suspended line: span X, rise Z, length L (inextensible)
    def tmaker(r):
        w = r.uniform(200.0, 3000.0)
        a = loguniform(r, 50.0, 3000.0)
        u0 = r.uniform(
            0.0, 0.8
        )  # anchor end at or beyond the vertex: no sag below the anchor
        u1 = u0 + r.uniform(0.2, 2.0)
        return dict(
            w=w,
            H=a * w,
            X=a * (u1 - u0),
            Z=a * (math.cosh(u1) - math.cosh(u0)),
            L=a * (math.sinh(u1) - math.sinh(u0)),
        )

    tcases = rng_cases(SEED + 6, tmaker)
    tref = "subsea/riser/free_standing_riser.py:jumper_catenary"
    run(
        "catenary",
        "two_point_horizontal_tension",
        tcases,
        [
            Member(
                tref,
                lambda c: jumper_catenary(c["X"], c["Z"], c["L"], c["w"]).a_m * c["w"],
            ),
            Member("analytic H of the generating catenary", lambda c: c["H"]),
            Member(
                "marine_ops/marine_analysis/catenary/solver.py:CatenarySolver.solve(EA=inf)",
                lambda c: (
                    CatenarySolver()
                    .solve(CatenaryInput(c["L"], c["X"], c["Z"], c["w"], math.inf))
                    .horizontal_tension
                ),
                bound=lambda c, v: 1e-6 * abs(v),
                note="tolerance 1e-6 (root and closure / max(L, 1 m))",
            ),
            Member(
                "floating_wind/fowt_static_checks.py:solve_catenary(EA=1e30)",
                lambda c: fowt_solve(
                    c["X"],
                    c["Z"],
                    c["L"],
                    c["w"],
                    1.0e30,
                    guess=(c["H"] * 1.1, c["w"] * c["L"]),
                )[0],
                bound=lambda c, v: 1e-9 * abs(v),
                note="fsolve xtol 1e-12",
            ),
        ],
        tref,
    )
    run(
        "catenary",
        "two_point_span_from_H",
        tcases,
        [
            Member("input:X", lambda c: c["X"]),
            Member(
                "marine_operations/towing/towline_analysis.py:solve_towline(horizontal_pull_n)",
                lambda c: (
                    solve_towline(
                        length_m=c["L"],
                        weight_n_m=c["w"],
                        rise_m=c["Z"],
                        horizontal_pull_n=c["H"],
                    ).span_m
                ),
                note="inverse: span from H",
            ),
        ],
        "input:X",
    )


def _angle_via_touchdown(simple, riser, c):
    q = math.radians(c["q"])
    a = c["d"] * math.sin(q) / (1.0 - math.sin(q))
    res = simple._solve_catenary_from_H(riser, a * 1000.0, c["d"], 1000.0)
    return {
        "S": res.arc_length,
        "X": res.horizontal_offset,
        "BendRadius": res.catenary_parameter,
    }


# ============================================================ 4. anode design
def group_anode() -> None:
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

    def mmaker(r):
        zinc = r.random() < 0.3
        return dict(
            I=loguniform(r, 1.0, 500.0),
            T=float(r.randint(10, 40)),
            u=r.choice((0.75, 0.8, 0.85, 0.9)),
            eps=780.0 if zinc else 2000.0,
            material="zinc" if zinc else "aluminium",
            m=r.uniform(50.0, 400.0),
        )

    mcases = rng_cases(SEED + 7, mmaker)

    def kref(c, eps=None):
        return kernel.anode_mass(
            c["I"], c["T"], eps if eps is not None else c["eps"], c["u"]
        )

    def b21_req(c):
        mat = c["material"]
        inputs = {
            "design_data": {"design_life": c["T"], "edition": "2021"},
            "anode": {
                "material": mat,
                "type": "stand_off",
                "individual_anode_mass_kg": c["m"],
                "utilization_factor": c["u"],
                "length_m": 2.0,
                "radius_m": 0.1,
            },
        }
        return b21._b401_anode_requirements(inputs, {"total_mean_A": c["I"]})

    def abs_req(c):
        inputs = {
            "anode": {
                "anode_Utilisation_factor": c["u"],
                "physical_properties": {"net_weight": c["m"]},
            }
        }
        return cp._abs_anode_mass_requirements(
            inputs, {"totals": {"mean": c["I"]}}, c["eps"], c["T"]
        )

    def ships_req(c):
        cfg = {
            "inputs": {
                "design_data": {"design_life": c["T"]},
                "current_demand": {"mean_current": c["I"]},
                "anode": {
                    "material": c["material"],
                    "single_anode_weight": c["m"],
                    "max_current_output": 1.0e9,
                    "utilization_factor": c["u"],
                },
                "environment": {"temperature": 20},
            }
        }
        return cp.get_anodes_required(cfg)["results"]["anode_sizing"]

    half = lambda dp: lambda c, v: 0.5 * 10.0 ** (-dp)  # noqa: E731
    kname = "cathodic_protection/_kernels.py:anode_mass"
    run(
        "anode",
        "net_anode_mass",
        mcases,
        [
            Member(kname, kref),
            Member(
                "cathodic_protection/dnv_rp_b401.py:anode_mass_requirement",
                lambda c: dnv_rp_b401.anode_mass_requirement(
                    c["I"], c["T"], c["eps"], c["u"], edition="2021"
                ),
            ),
            Member(
                "cathodic_protection/iso_15589_2.py:anode_mass_requirement",
                lambda c: iso_15589_2.anode_mass_requirement(
                    c["I"], c["T"], c["eps"], c["u"]
                ),
            ),
            Member(
                "cathodic_protection/anode_sizing.py:calculate_anode_mass",
                lambda c: anode_sizing.calculate_anode_mass(
                    c["I"], c["T"], c["u"], c["eps"]
                ),
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cp_sacrificial_anode_b401.py:net_anode_mass",
                lambda c: sac.net_anode_mass(
                    I_c=c["I"], T=c["T"], u=c["u"], epsilon=c["eps"]
                ),
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cp_DNV_RP_B401_2021.py:_b401_anode_requirements",
                lambda c: b21_req(c)["total_mass_kg"],
                lambda c: kref(c, b21_req(c)["electrochemical_capacity_Ah_kg"]),
                bound=half(2),
                note="epsilon from B401 2021 table; output rounded to 0.01 kg",
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:"
                "CathodicProtection._abs_anode_mass_requirements",
                lambda c: abs_req(c)["total_mass_kg"],
                bound=half(6),
                note="output rounded to 1e-6 kg",
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:"
                "CathodicProtection.get_anodes_required",
                lambda c: ships_req(c)["total_weight_required_kg"],
                bound=half(2),
                note="ABS Ships Dec 2017; output rounded to 0.01 kg",
            ),
        ],
        kname,
    )

    cname = "cathodic_protection/_kernels.py:anode_count"
    run(
        "anode",
        "anode_count_by_mass",
        mcases,
        [
            Member(cname, lambda c: kernel.anode_count(kref(c), c["m"])),
            Member(
                "cathodic_protection/dnv_rp_b401.py:number_of_anodes",
                lambda c: dnv_rp_b401.number_of_anodes(kref(c), c["m"], edition="2021"),
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cp_sacrificial_anode_b401.py:anode_count",
                lambda c: sac.anode_count(m_net=kref(c), m_anode=c["m"]),
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cp_DNV_RP_B401_2021.py:_b401_anode_requirements",
                lambda c: b21_req(c)["anode_count"],
                lambda c: kernel.anode_count(
                    kref(c, b21_req(c)["electrochemical_capacity_Ah_kg"]), c["m"]
                ),
                note="epsilon from B401 2021 table",
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:"
                "CathodicProtection._abs_anode_mass_requirements",
                lambda c: abs_req(c)["anode_count"],
                note="ceil(round(M/m, 9))",
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:"
                "CathodicProtection.get_anodes_required",
                lambda c: ships_req(c)["anodes_by_weight"],
            ),
        ],
        cname,
    )

    # Slender stand-off resistance (rho ohm m, L m, r m); L/r spans the 4r boundary.
    def rmaker(r):
        L = r.uniform(0.3, 3.0)
        return dict(
            rho=r.uniform(0.2, 0.35), L=L, r=L / loguniform(r, 2.0, 40.0), offset=0.35
        )

    rcases = rng_cases(SEED + 8, rmaker)
    rname = "cathodic_protection/_kernels.py:slender_standoff"

    def ships_r(c):
        cfg = {
            "inputs": {
                "environment": {"seawater_resistivity": c["rho"] * 100.0},
                "anode": {
                    "type": "slender",
                    "length_cm": c["L"] * 100.0,
                    "radius_cm": c["r"] * 100.0,
                },
            }
        }
        cp.calculate_anode_resistance(cfg)
        return cfg["results"]["anode_resistance"]["resistance_ohms"]

    def long_only(c):
        return (c["rho"] / (2 * math.pi * c["L"])) * (math.log(4 * c["L"] / c["r"]) - 1)

    run(
        "anode",
        "resistance_slender_standoff",
        rcases,
        [
            Member(rname, lambda c: kernel.slender_standoff(c["rho"], c["L"], c["r"])),
            Member(
                "cathodic_protection/dnv_rp_b401.py:anode_resistance_slender_standoff",
                lambda c: dnv_rp_b401.anode_resistance_slender_standoff(
                    c["rho"], c["L"], c["r"], edition="2021"
                ),
            ),
            Member(
                "cathodic_protection/iso_15589_2.py:anode_resistance",
                lambda c: iso_15589_2.anode_resistance(c["rho"], c["L"], c["r"]),
            ),
            Member(
                "cathodic_protection/anode_sizing.py:calculate_anode_resistance(STAND_OFF)",
                lambda c: anode_sizing.calculate_anode_resistance(
                    AnodeType.STAND_OFF, c["L"], c["r"], c["rho"]
                ),
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cp_DNV_RP_B401_2021.py:_b401_anode_resistance",
                lambda c: b21._b401_anode_resistance(
                    {
                        "environment": {"seawater_resistivity_ohm_m": c["rho"]},
                        "anode": {
                            "type": "stand_off",
                            "length_m": c["L"],
                            "radius_m": c["r"],
                        },
                    }
                ),
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:"
                "CathodicProtection._abs_anode_resistance",
                lambda c: cp._abs_anode_resistance(
                    {
                        "anode": {
                            "geometry": {
                                "type": "slender_offset",
                                "length_m": c["L"],
                                "radius_m": c["r"],
                                "offset_m": c["offset"],
                            }
                        }
                    },
                    c["rho"],
                ),
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:"
                "CathodicProtection.calculate_anode_resistance",
                ships_r,
                bound=half(6),
                note="ABS Ships Dec 2017; long formula for every L/r; ohm-cm, cm; rounded 1e-6 ohm",
            ),
            Member(
                "cathodic_protection/api_rp_1632.py:anode_resistance_vertical_rod",
                lambda c: api_rp_1632.anode_resistance_vertical_rod(
                    c["rho"], c["L"], 2 * c["r"]
                ),
                note="Dwight vertical rod, API RP 1632 (1996); d = 2r",
            ),
            Member(
                "cathodic_protection/iccp_design.py:single_vertical_anode_resistance",
                lambda c: iccp_design.single_vertical_anode_resistance(
                    c["rho"], c["L"], 2 * c["r"]
                ),
                note="Dwight single rod, DoD TSEWG TP-16 (2017); d = 2r",
            ),
        ],
        rname,
    )
    run(
        "anode",
        "resistance_slender_standoff_long_form_only",
        rcases,
        [
            Member("Table 10-7 long form for every L/r", long_only),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:"
                "CathodicProtection.calculate_anode_resistance",
                ships_r,
                bound=half(6),
            ),
            Member(
                "cathodic_protection/api_rp_1632.py:anode_resistance_vertical_rod",
                lambda c: api_rp_1632.anode_resistance_vertical_rod(
                    c["rho"], c["L"], 2 * c["r"]
                ),
            ),
            Member(
                "cathodic_protection/iccp_design.py:single_vertical_anode_resistance",
                lambda c: iccp_design.single_vertical_anode_resistance(
                    c["rho"], c["L"], 2 * c["r"]
                ),
            ),
        ],
        "Table 10-7 long form for every L/r",
    )

    # Flush-mounted resistance; length/width spans the 4x boundary.
    def fmaker(r):
        L = r.uniform(0.3, 2.0)
        W = L / loguniform(r, 1.5, 12.0)
        H = W * r.uniform(0.2, 1.0)
        return dict(rho=r.uniform(0.2, 0.35), L=L, W=W, H=H, A=L * W)

    fcases = rng_cases(SEED + 9, fmaker)

    def kflush(c):
        if c["L"] >= 4 * max(c["W"], c["H"]):
            return kernel.long_flush(c["rho"], c["L"], c["W"], c["H"])
        return kernel.short_flush_or_bracelet(c["rho"], c["A"])

    def abs_flush(c):
        long = c["L"] >= 4 * max(c["W"], c["H"])
        geom = (
            {"type": "long_flush", "length_m": c["L"], "width_m": c["W"]}
            if long
            else {"type": "short_flush", "exposed_area_m2": c["A"]}
        )
        return cp._abs_anode_resistance({"anode": {"geometry": geom}}, c["rho"])

    inch = 0.0254
    fname = (
        "Table 10-7 flush selection via _kernels.long_flush / short_flush_or_bracelet"
    )
    run(
        "anode",
        "resistance_flush_mounted",
        fcases,
        [
            Member(fname, kflush),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cp_sacrificial_anode_b401.py:anode_resistance_flush",
                lambda c: sac.anode_resistance_flush(
                    rho=c["rho"],
                    L=c["L"],
                    width_m=c["W"],
                    thickness_m=c["H"],
                    exposed_area_m2=c["A"],
                ),
            ),
            Member(
                "cathodic_protection/anode_sizing.py:calculate_anode_resistance(FLUSH_MOUNT)",
                lambda c: anode_sizing.calculate_anode_resistance(
                    AnodeType.FLUSH_MOUNT,
                    c["L"],
                    c["W"] / 2,
                    c["rho"],
                    c["W"],
                    c["H"],
                    c["A"],
                ),
            ),
            Member(
                "cathodic_protection/dnv_rp_b401.py:flush_anode_resistance",
                lambda c: dnv_rp_b401.flush_anode_resistance(
                    c["rho"] * 100.0,
                    c["L"] / inch,
                    c["W"] / inch,
                    c["H"] / inch,
                    1.0,
                    edition="2021",
                ),
                note="ohm-cm and inches",
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cp_DNV_RP_B401_2021.py:_b401_anode_resistance",
                lambda c: b21._b401_anode_resistance(
                    {
                        "environment": {"seawater_resistivity_ohm_m": c["rho"]},
                        "anode": {
                            "type": "flush_mounted",
                            "length_m": c["L"],
                            "width_m": c["W"],
                            "thickness_m": c["H"],
                            "exposed_area_m2": c["A"],
                        },
                    }
                ),
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:"
                "CathodicProtection._abs_anode_resistance",
                abs_flush,
                note="type chosen by caller (long_flush / short_flush)",
            ),
        ],
        fname,
    )

    def bmaker(r):
        return dict(rho=r.uniform(0.2, 0.35), A=r.uniform(0.2, 3.0))

    bcases = rng_cases(SEED + 10, bmaker)

    def ships_flush(c):
        cfg = {
            "inputs": {
                "environment": {"seawater_resistivity": c["rho"] * 100.0},
                "anode": {"type": "flush", "surface_area_cm2": c["A"] * 1.0e4},
            }
        }
        cp.calculate_anode_resistance(cfg)
        return cfg["results"]["anode_resistance"]["resistance_ohms"]

    bname = "cathodic_protection/_kernels.py:short_flush_or_bracelet"
    run(
        "anode",
        "resistance_short_flush_or_bracelet",
        bcases,
        [
            Member(bname, lambda c: kernel.short_flush_or_bracelet(c["rho"], c["A"])),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cp_sacrificial_anode_b401.py:anode_resistance_bracelet",
                lambda c: sac.anode_resistance_bracelet(rho=c["rho"], A=c["A"]),
            ),
            Member(
                "cathodic_protection/anode_sizing.py:calculate_anode_resistance(BRACELET)",
                lambda c: anode_sizing.calculate_anode_resistance(
                    AnodeType.BRACELET, 1.0, 0.5, c["rho"], exposed_area_m2=c["A"]
                ),
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cp_DNV_RP_B401_2021.py:_b401_anode_resistance",
                lambda c: b21._b401_anode_resistance(
                    {
                        "environment": {"seawater_resistivity_ohm_m": c["rho"]},
                        "anode": {"type": "bracelet", "exposed_area_m2": c["A"]},
                    }
                ),
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:"
                "CathodicProtection._abs_anode_resistance",
                lambda c: cp._abs_anode_resistance(
                    {
                        "anode": {
                            "geometry": {
                                "type": "short_flush",
                                "exposed_area_m2": c["A"],
                            }
                        }
                    },
                    c["rho"],
                ),
            ),
            Member(
                "infrastructure/base_solvers/hydrodynamics/cathodic_protection.py:"
                "CathodicProtection.calculate_anode_resistance",
                ships_flush,
                bound=half(6),
                note="ABS Ships Dec 2017; ohm-cm, cm2; rounded 1e-6 ohm",
            ),
        ],
        bname,
    )


def main() -> None:
    group_drag()
    group_dispersion()
    group_catenary()
    group_anode()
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
