"""Duplicate-engine audit: hoop/combined stress, column/plate buckling, tubular sections.

Runs every callable implementation of each calculation on the same 50
deterministic cases (fixed seed), adapted to a common SI signature, and writes
``docs/audits/duplicate-engines-2026-12-20/stress_buckling_sections.csv`` with
columns group, formula, member, case, value, reference_member, rel_diff.

``rel_diff`` is value / reference - 1. The reference is the canonical member
of the same formula variant. For the first member of a variant that is not the
group's base variant, the reference is the base-variant canonical member, so
the row gives the size of the variant difference (not a defect).

Run: uv run python scripts/audits/duplicate_engines/stress_buckling_sections.py
"""

from __future__ import annotations

import csv
import math
import sys
from collections import defaultdict
from dataclasses import dataclass
from decimal import Decimal
from pathlib import Path
from types import SimpleNamespace
from typing import Callable

import numpy as np

REPO = Path(__file__).resolve().parents[3]
OUT = REPO / "docs/audits/duplicate-engines-2026-12-20/stress_buckling_sections.csv"
SEED = 20261220
N_CASES = 50
INCH = 0.0254
PSI = 6894.757293168361  # Pa per psi (lbf/in^2, exact from lbf and inch)
KSI = 1000.0 * PSI


@dataclass
class Member:
    group: str
    formula: str
    name: str
    fn: Callable[[dict], float | None]  # SI case -> SI value, None = outside domain


def _rel(value: float, ref: float) -> float:
    return value / ref - 1.0


# ---------------------------------------------------------------------------
# Group 1: hoop stress and von Mises / equivalent stress
# ---------------------------------------------------------------------------


def hoop_cases(rng) -> list[dict]:
    cases = []
    for _ in range(N_CASES):
        d = float(rng.uniform(0.1, 1.2))  # OD, m
        t = d / float(rng.uniform(10.0, 60.0))
        p = float(rng.uniform(1.0e6, 50.0e6))  # Pa
        cases.append({"D": d, "t": t, "p": p})
    return cases


def hoop_members() -> list[Member]:
    from digitalmodel.asset_integrity import cylinder_pressure_limits as cpl
    from digitalmodel.asset_integrity.pipeline_skill import _hoop_stress_mpa
    from digitalmodel.structural.jacket_topside.hydrostatic_checks import hoop_stress
    from digitalmodel.structural.stress import pipe_wall_stress as pws
    from digitalmodel.structural.stress.vm_stress import (
        MaterialProperties as VmMaterial,
    )
    from digitalmodel.structural.stress.vm_stress import (
        PipeGeometry,
        PipeStressAnalyzer,
    )
    from digitalmodel.structural.structural_analysis.models import MaterialProperties
    from digitalmodel.structural.structural_analysis.stress_calculator import (
        StressCalculator,
    )
    from digitalmodel.well.tubulars.design_envelope import compute_hoop_stress

    calc = StressCalculator(MaterialProperties(355, 510, 210000, 0.3, 7850))
    vm_mat = VmMaterial(
        yield_strength=450e6,
        ultimate_strength=535e6,
        elastic_modulus=207e9,
        poisson_ratio=0.3,
    )

    def api2a(c):  # ksi, in
        return hoop_stress(c["p"] / KSI, c["D"] / INCH, c["t"] / INCH) * KSI

    def skill(c):  # MPa, mm
        return _hoop_stress_mpa(c["p"] / 1e6, c["D"] * 1e3, c["t"] * 1e3) * 1e6

    def stress_calc(c):  # MPa, m (inner radius)
        return calc.hoop_stress(c["p"] / 1e6, (c["D"] - 2 * c["t"]) / 2, c["t"]) * 1e6

    def vm_analyzer(c):  # Pa, m
        an = PipeStressAnalyzer(PipeGeometry(c["D"], c["t"]), vm_mat)
        return an.calculate_pressure_stresses(c["p"], 0.0)["circumferential"]

    def tubulars(c):  # psi, in
        return (
            compute_hoop_stress(
                c["p"] / PSI, c["D"] / INCH, (c["D"] - 2 * c["t"]) / INCH
            )
            * PSI
        )

    def lame(c):
        inp = pws.PipeWallStressInput(
            c["D"] / 2, c["D"] / 2 - c["t"], 0.0, c["p"], 0, 0, 0, 0
        )
        return c["p"] * pws.pipe_pressure_factors(inp, 0.0).hoop_multiplier

    def _cpl(c):
        return cpl.hoop_pressure_limits(
            cpl.CylinderPressureInputs(
                inner_radius_m=c["D"] / 2 - c["t"],
                wall_thickness_m=c["t"],
                pressure_pa=c["p"],
                allowable_stress_pa=1.0e12,
                joint_efficiency_ratio=1.0,
                supplemental_thickness_m=0.0,
                longitudinal_pressure_coefficient_ratio=0.4,
            )
        )

    g = "hoop"
    return [
        Member(
            g,
            "thin_wall_OD pD/2t",
            "jacket_topside.hydrostatic_checks:hoop_stress",
            api2a,
        ),
        Member(
            g,
            "thin_wall_OD pD/2t",
            "asset_integrity.pipeline_skill:_hoop_stress_mpa",
            skill,
        ),
        Member(
            g,
            "thin_wall_ID p(D-2t)/2t",
            "structural_analysis.stress_calculator:StressCalculator.hoop_stress",
            stress_calc,
        ),
        Member(
            g,
            "lame_inner p(ro2+ri2)/(ro2-ri2)",
            "stress.vm_stress:PipeStressAnalyzer.calculate_pressure_stresses",
            vm_analyzer,
        ),
        Member(
            g,
            "mean_diameter p(D-t)/2t",
            "well.tubulars.design_envelope:compute_hoop_stress",
            tubulars,
        ),
        Member(
            g,
            "lame_inner p(ro2+ri2)/(ro2-ri2)",
            "stress.pipe_wall_stress:pipe_pressure_factors",
            lame,
        ),
        Member(
            g,
            "asme_ug27 p(ri+0.6t)/t",
            "asset_integrity.cylinder_pressure_limits:hoop_pressure_limits[rational]",
            lambda c: _cpl(c).rational_required_allowable_stress_pa,
        ),
        Member(
            g,
            "api579_log p/ln(1+t/ri)",
            "asset_integrity.cylinder_pressure_limits:hoop_pressure_limits[thick]",
            lambda c: _cpl(c).thick_required_allowable_stress_pa,
        ),
    ]


def hoop_analytic_ratio(formula: str, c: dict) -> float:
    """Exact ratio of a variant to the thin-wall OD value pD/2t."""
    d, t = c["D"], c["t"]
    ro, ri = d / 2, d / 2 - t
    return {
        "thin_wall_OD pD/2t": 1.0,
        "thin_wall_ID p(D-2t)/2t": (d - 2 * t) / d,
        "mean_diameter p(D-t)/2t": (d - t) / d,
        "lame_inner p(ro2+ri2)/(ro2-ri2)": (ro**2 + ri**2)
        / (ro**2 - ri**2)
        * 2
        * t
        / d,
        "asme_ug27 p(ri+0.6t)/t": (ri + 0.6 * t) / t * 2 * t / d,
        "api579_log p/ln(1+t/ri)": 1.0 / math.log1p(t / ri) * 2 * t / d,
    }[formula]


def vm_cases(rng) -> list[dict]:
    cases = []
    for _ in range(N_CASES):
        s = rng.uniform(-400e6, 400e6, size=3)
        tau = rng.uniform(-150e6, 150e6, size=3)
        cases.append(
            {
                "sx": float(s[0]),
                "sy": float(s[1]),
                "sz": float(s[2]),
                "txy": float(tau[0]),
                "tyz": float(tau[1]),
                "tzx": float(tau[2]),
            }
        )
    return cases


def vm_members() -> list[Member]:
    from digitalmodel.ansys.cylinder_results import von_mises as ansys_vm
    from digitalmodel.fatigue.multiaxial_fatigue import StressState as FatigueState
    from digitalmodel.fatigue.multiaxial_fatigue import von_mises_equivalent
    from digitalmodel.infrastructure.base_solvers.structural.utils.post_processing import (
        compute_von_mises,
    )
    from digitalmodel.solvers.calculix.result_parser import _von_mises as ccx_vm
    from digitalmodel.structural.parachute.member_check import von_mises_tube
    from digitalmodel.structural.stress.vm_stress import calculate_vm_stress
    from digitalmodel.structural.structural_analysis.models import StressState
    from digitalmodel.structural.structural_analysis.panel_buckling import (
        StiffenedPanelBucklingAnalyzer,
    )
    from digitalmodel.well.tubulars.design_envelope import compute_vme_stress

    def ansys(c):  # Decimal MPa, one shear component (tau_rz)
        args = [Decimal(repr(c[k] / 1e6)) for k in ("sx", "sy", "sz", "txy")]
        return float(ansys_vm(*args)) * 1e6

    def fatigue(c):  # MPa, rounded to 0.001 by the member
        st = FatigueState(
            sigma_x=c["sx"] / 1e6,
            sigma_y=c["sy"] / 1e6,
            sigma_z=c["sz"] / 1e6,
            tau_xy=c["txy"] / 1e6,
            tau_yz=c["tyz"] / 1e6,
            tau_xz=c["tzx"] / 1e6,
        )
        return von_mises_equivalent(st).equivalent_stress_range * 1e6

    g = "von_mises"
    f3, f1s, fps, fu = (
        "3D full tensor",
        "3D one shear (txy)",
        "plane stress (sx,sy,txy)",
        "uniaxial+shear (sx,txy)",
    )
    return [
        Member(
            g,
            f3,
            "stress.vm_stress:calculate_vm_stress",
            lambda c: calculate_vm_stress(
                c["sx"], c["sy"], c["sz"], c["txy"], c["tyz"], c["tzx"]
            ),
        ),
        Member(
            g,
            f3,
            "structural_analysis.models:StressState.von_mises",
            lambda c: float(
                StressState(
                    c["sx"], c["sy"], c["sz"], c["txy"], c["tzx"], c["tyz"]
                ).von_mises()
            ),
        ),
        Member(
            g,
            f3,
            "base_solvers.structural.utils.post_processing:compute_von_mises",
            lambda c: float(
                compute_von_mises(
                    c["sx"], c["sy"], c["sz"], c["txy"], c["tyz"], c["tzx"]
                )
            ),
        ),
        Member(
            g,
            f3,
            "solvers.calculix.result_parser:_von_mises",
            lambda c: ccx_vm(c["sx"], c["sy"], c["sz"], c["txy"], c["tyz"], c["tzx"]),
        ),
        Member(g, f3, "fatigue.multiaxial_fatigue:von_mises_equivalent", fatigue),
        Member(
            g,
            f1s,
            "stress.vm_stress:calculate_vm_stress",
            lambda c: calculate_vm_stress(c["sx"], c["sy"], c["sz"], c["txy"]),
        ),
        Member(g, f1s, "ansys.cylinder_results:von_mises", ansys),
        Member(
            g,
            fps,
            "stress.vm_stress:calculate_vm_stress",
            lambda c: calculate_vm_stress(c["sx"], c["sy"], 0.0, c["txy"]),
        ),
        Member(
            g,
            fps,
            "structural_analysis.panel_buckling:StiffenedPanelBucklingAnalyzer._von_mises",
            lambda c: StiffenedPanelBucklingAnalyzer._von_mises(
                c["sx"], c["sy"], c["txy"]
            ),
        ),
        Member(
            g,
            fps,
            "well.tubulars.design_envelope:compute_vme_stress",
            lambda c: (
                compute_vme_stress(c["sx"] / PSI, c["sy"] / PSI, c["txy"] / PSI) * PSI
            ),
        ),
        Member(
            g,
            fu,
            "stress.vm_stress:calculate_vm_stress",
            lambda c: calculate_vm_stress(c["sx"], 0.0, 0.0, c["txy"]),
        ),
        Member(
            g,
            fu,
            "parachute.member_check:von_mises_tube",
            lambda c: von_mises_tube(c["sx"] / PSI, 0.0, c["txy"] / PSI) * PSI,
        ),
    ]


# ---------------------------------------------------------------------------
# Group 2: column (Euler / Johnson / Perry) and plate buckling
# ---------------------------------------------------------------------------


def column_cases(rng) -> list[dict]:
    cases = []
    curves = {"a0": 0.13, "a": 0.21, "b": 0.34, "c": 0.49, "d": 0.76}
    names = list(curves)
    for i in range(N_CASES):
        d = float(rng.uniform(0.2, 1.5))
        t = d / float(rng.uniform(15.0, 60.0))
        e = float(rng.uniform(200e9, 210e9))
        fy = float(rng.uniform(235e6, 500e6))
        length = float(rng.uniform(2.0, 40.0))
        k = float(rng.choice([0.65, 0.8, 1.0, 1.2, 2.0]))
        se_ratio = float(rng.uniform(0.2, 5.0))  # sigma_E / fy for Johnson
        lam = float(rng.uniform(0.25, 2.5))  # reduced slenderness for Perry
        curve = names[i % len(names)]
        cases.append(
            {
                "D": d,
                "t": t,
                "E": e,
                "fy": fy,
                "L": length,
                "K": k,
                "sigma_E": se_ratio * fy,
                "lam": lam,
                "curve": curve,
                "alpha": curves[curve],
            }
        )
    return cases


def _tube_ia(c):
    di = c["D"] - 2 * c["t"]
    return math.pi / 64 * (c["D"] ** 4 - di**4), math.pi / 4 * (c["D"] ** 2 - di**2)


def column_members() -> list[Member]:
    from digitalmodel.marine_ops.jackup_failure_sequence import member_capacity
    from digitalmodel.riser.effective_tension import Pipe, buckling_screen
    from digitalmodel.structural.fe.elastic_buckling_workflow import (
        _euler_reference_load,
    )
    import importlib

    mc = importlib.import_module("digitalmodel.structural.jacket_topside.member_checks")
    from digitalmodel.structural.plate_capacity.perry_robertson import (
        perry_robertson_strength_ratio,
    )
    from digitalmodel.structural.structural_analysis.abs_panel_buckling import _stresses
    from digitalmodel.structural.structural_analysis.buckling import (
        ColumnBucklingAnalyzer,
        PlateBucklingAnalyzer,
    )
    from digitalmodel.structural.structural_analysis.models import MaterialProperties
    from digitalmodel.structural.structural_analysis.panel_buckling import (
        StiffenedPanelBucklingAnalyzer,
    )

    def mat(c):
        return MaterialProperties(
            c["fy"] / 1e6, 1.2 * c["fy"] / 1e6, c["E"] / 1e6, 0.3, 7850
        )

    def euler_ref(c):  # N, mm
        i, _ = _tube_ia(c)
        return ColumnBucklingAnalyzer(mat(c)).euler_buckling_load(
            i * 1e12, c["K"] * c["L"] * 1e3
        )

    def euler_fe(c):
        i, _ = _tube_ia(c)
        model = SimpleNamespace(elements=[SimpleNamespace(E=c["E"], I=i, L=c["L"])])
        settings = {"reference": {"length": c["L"], "effective_length_factor": c["K"]}}
        return _euler_reference_load(settings, model)

    def euler_jackup(c):  # kN, kPa; huge yield so the Euler branch governs
        cap = member_capacity(c["D"], c["t"], c["K"] * c["L"], c["E"] / 1e3, 1e30)
        return cap.axial_capacity_kn * 1e3

    def euler_riser(c):
        pipe = Pipe(c["D"] - 2 * c["t"], c["D"])
        return buckling_screen(
            pipe,
            effective_tension_n=0.0,
            youngs_modulus_pa=c["E"],
            conduit_id_m=2 * c["D"],
            effective_length_m=c["K"] * c["L"],
            helical_pitch_m=c["L"],
        ).sinusoidal_critical_n

    def euler_api2a_fs(
        c,
    ):  # F'e = 12 pi^2 E / (23 (KL/r)^2), ksi; x 23/12 -> Euler stress x A
        i, a = _tube_ia(c)
        slender = c["K"] * c["L"] / math.sqrt(i / a)
        return mc._euler_fe(c["E"] / KSI, slender) * KSI * a

    def jo_ref(c):
        return PlateBucklingAnalyzer(mat(c)).johnson_ostenfeld(c["sigma_E"] / 1e6) * 1e6

    def jo_abs(c):
        return _stresses(c["sigma_E"] / 1e6, c["fy"] / 1e6).critical * 1e6

    def jo_api2a(c):
        """API RP 2A-WSD Fa x FS (Eq. 3.2.2-1/-2) for a stocky-wall tube (D/t <= 60)."""
        e_ksi, fy_ksi = c["E"] / KSI, c["fy"] / KSI
        slender = math.pi * math.sqrt(e_ksi / (c["sigma_E"] / KSI))
        d, t = 40.0, 1.0  # D/t = 40 <= 60: Fy is not replaced by local buckling
        r = math.sqrt((d**2 + (d - 2 * t) ** 2) / 16)
        sec = mc.TubularSection(d, t, fy_ksi, e_ksi, effective_length=slender * r)
        fa = mc._allowable_compression(sec)
        cc = math.sqrt(2 * math.pi**2 * e_ksi / fy_ksi)
        s = sec.slenderness_ratio
        fs = 5 / 3 + 3 * (s / cc) / 8 - (s / cc) ** 3 / 8 if s < cc else 23 / 12
        return fa * fs * KSI

    def pr_ref(c):
        eta = c["alpha"] * (c["lam"] - 0.2)
        return perry_robertson_strength_ratio(
            reduced_slenderness=c["lam"], imperfection_parameter=eta
        )

    def pr_ec3(c):
        return ColumnBucklingAnalyzer(mat(c)).reduction_factor(c["lam"], c["curve"])

    def pr_dnv(c):
        # mu = (0.34 + 0.08 z/i)(lam - 0.2) = alpha (lam - 0.2)  =>  z/i = (alpha - 0.34)/0.08
        fe = c["fy"] / c["lam"] ** 2
        out = StiffenedPanelBucklingAnalyzer._column_strength(
            c["fy"], fe, (c["alpha"] - 0.34) / 0.08, 1.0
        )
        return out["fk"] / c["fy"]

    g = "column_buckling"
    return [
        Member(
            g,
            "euler_load pi2EI/(KL)2",
            "structural_analysis.buckling:ColumnBucklingAnalyzer.euler_buckling_load",
            euler_ref,
        ),
        Member(
            g,
            "euler_load pi2EI/(KL)2",
            "fe.elastic_buckling_workflow:_euler_reference_load",
            euler_fe,
        ),
        Member(
            g,
            "euler_load pi2EI/(KL)2",
            "marine_ops.jackup_failure_sequence:member_capacity",
            euler_jackup,
        ),
        Member(
            g,
            "euler_load pi2EI/(KL)2",
            "riser.effective_tension:buckling_screen",
            euler_riser,
        ),
        Member(
            g,
            "euler_allowable_api2a F'e=12pi2E/23(KL/r)2",
            "jacket_topside.member_checks:_euler_fe",
            euler_api2a_fs,
        ),
        Member(
            g,
            "johnson_ostenfeld",
            "structural_analysis.buckling:PlateBucklingAnalyzer.johnson_ostenfeld",
            jo_ref,
        ),
        Member(
            g,
            "johnson_ostenfeld",
            "structural_analysis.abs_panel_buckling:_stresses",
            jo_abs,
        ),
        Member(
            g,
            "johnson_ostenfeld",
            "jacket_topside.member_checks:_allowable_compression[xFS]",
            jo_api2a,
        ),
        Member(
            g,
            "perry_robertson chi",
            "plate_capacity.perry_robertson:perry_robertson_strength_ratio",
            pr_ref,
        ),
        Member(
            g,
            "perry_robertson chi",
            "structural_analysis.buckling:ColumnBucklingAnalyzer.reduction_factor",
            pr_ec3,
        ),
        Member(
            g,
            "perry_robertson chi",
            "structural_analysis.panel_buckling:StiffenedPanelBucklingAnalyzer._column_strength",
            pr_dnv,
        ),
    ]


def plate_cases(rng) -> list[dict]:
    cases = []
    for _ in range(N_CASES):
        b = float(rng.uniform(500.0, 900.0))  # loaded-edge width / web depth, mm
        alpha = float(rng.uniform(0.5, 4.0))  # a / b, a parallel to compression
        t = float(rng.uniform(8.0, 25.0))
        e = float(rng.uniform(200000.0, 210000.0))  # MPa
        cases.append({"b": b, "a": alpha * b, "t": t, "E": e, "nu": 0.3})
    return cases


def plate_members() -> list[Member]:
    from digitalmodel.infrastructure.base_solvers.structural.plate_buckling import (
        PlateBuckling as LegacyPlate,
    )
    from digitalmodel.infrastructure.calculations.plate_buckling import (
        ElasticBucklingCalculator,
    )
    from digitalmodel.structural.plate_capacity.classical_elastic_buckling import (
        rectangular_plate_elastic_buckling_stress,
    )
    from digitalmodel.structural.plate_capacity.elastic_buckling import (
        square_plate_elastic_buckling_stress,
    )
    from digitalmodel.structural.structural_analysis import abs_panel_buckling as absb
    from digitalmodel.structural.structural_analysis import corrugated_bulkhead as cb
    from digitalmodel.structural.structural_analysis.buckling import (
        PlateBucklingAnalyzer,
    )
    from digitalmodel.structural.structural_analysis.girder_web_frame import (
        WebPanel,
        web_shear_buckling_coefficient,
        web_shear_buckling_stress,
    )
    from digitalmodel.structural.structural_analysis.models import (
        MaterialProperties,
        PlateGeometry,
    )
    from digitalmodel.structural.structural_analysis.panel_buckling import (
        StiffenedPanelBucklingAnalyzer,
        StiffenedPanelGeometry,
        StiffenerGeometry,
    )

    def mat(c):  # huge yield: Johnson-Ostenfeld leaves the elastic value unchanged
        return MaterialProperties(1e12, 2e12, c["E"], c["nu"], 7850)

    def base(c):
        return math.pi**2 * c["E"] / (12 * (1 - c["nu"] ** 2)) * (c["t"] / c["b"]) ** 2

    def plate(c):
        return PlateGeometry(c["a"], c["b"], c["t"])

    def panel(c):
        st = StiffenerGeometry(300.0, 12.0, 100.0, 15.0, c["b"], "tee")
        return StiffenedPanelGeometry(c["a"], c["t"], st)

    def legacy(c):
        lp = LegacyPlate()
        props = {
            "s/l": c["b"] / c["a"],
            "t/s": c["t"] / c["b"],
            "young_modulus": c["E"],
            "poisson_ratio": c["nu"],
        }
        k = lp.get_buckling_coefficient({"buckling_coefficient": 4.0}, props)
        return lp.get_elastic_resistance({}, props, k)

    def abs_plate(c):
        if c["b"] > c["a"]:
            return None  # ABS 3-2-A4/3.1 requires width <= length
        return absb.plate_buckling(plate(c), mat(c))

    def check_tau(c):  # back-calculate tau_cr from the interaction with sigma_x = 0
        util = (
            PlateBucklingAnalyzer(mat(c))
            .check_plate_buckling(plate(c), 0.0, tau=1.0, gamma_m=1.0)
            .utilization
        )
        return 1.0 / math.sqrt(util)

    def corrugated(c):
        geom = cb.CorrugatedBulkheadGeometry(
            flange_width_mm=800.0,
            web_width_mm=c["b"],
            thickness_mm=c["t"],
            corrugation_angle_deg=60.0,
            span_mm=c["a"],
        )
        return cb._web_shear_buckling_stress(geom, mat(c))

    ecalc = ElasticBucklingCalculator()
    g = "plate_buckling"
    fl = "longitudinal classical min_m k"
    fk4 = "longitudinal k=4"
    fh = "longitudinal k=(a/b+b/a)^2 a<b, else 4"
    fd = "longitudinal DNV-RP-C201 3.62E(t/s)^2"
    fa = "longitudinal ABS 0.9mE(t/s)^2, m=4"
    fs = "shear classical k_tau (both a/b branches)"
    fsd = "shear DNV-RP-C201 5.0E(t/s)^2"
    fsa = "shear ABS 0.9k_tE(t/s)^2"
    MPA = 1e6
    return [
        Member(
            g,
            fl,
            "plate_capacity.classical_elastic_buckling:rectangular_plate_elastic_buckling_stress",
            lambda c: (
                rectangular_plate_elastic_buckling_stress(
                    youngs_modulus=c["E"],
                    poisson_ratio=c["nu"],
                    thickness=c["t"],
                    length=c["a"],
                    width=c["b"],
                )
                * MPA
            ),
        ),
        Member(
            g,
            fk4,
            "plate_capacity.elastic_buckling:square_plate_elastic_buckling_stress",
            lambda c: (
                square_plate_elastic_buckling_stress(
                    youngs_modulus=c["E"],
                    poisson_ratio=c["nu"],
                    thickness=c["t"],
                    side_length=c["b"],
                )
                * MPA
            ),
        ),
        Member(
            g,
            fk4,
            "calculations.plate_buckling:ElasticBucklingCalculator.calculate_longitudinal_buckling_stress",
            lambda c: ecalc.calculate_longitudinal_buckling_stress(
                c["E"] * MPA, c["nu"], c["t"] / 1e3, c["b"] / 1e3, c["a"] / 1e3
            ),
        ),
        Member(
            g,
            fk4,
            "base_solvers.structural.plate_buckling:PlateBuckling.get_elastic_resistance[long]",
            lambda c: legacy(c)["elastic_resistance_longtudinal_stress"] * MPA,
        ),
        Member(
            g,
            fh,
            "structural_analysis.buckling:PlateBucklingAnalyzer.elastic_buckling_stress",
            lambda c: (
                PlateBucklingAnalyzer(mat(c)).elastic_buckling_stress(plate(c)) * MPA
            ),
        ),
        Member(
            g,
            fd,
            "structural_analysis.panel_buckling:StiffenedPanelBucklingAnalyzer.plate_elastic_reference[fEpx]",
            lambda c: (
                StiffenedPanelBucklingAnalyzer(mat(c)).plate_elastic_reference(
                    panel(c)
                )["fEpx"]
                * MPA
            ),
        ),
        Member(
            g,
            fa,
            "structural_analysis.abs_panel_buckling:plate_buckling[sigma_e]",
            lambda c: (
                None if abs_plate(c) is None else abs_plate(c).compression.elastic * MPA
            ),
        ),
        Member(
            g,
            fs,
            "structural_analysis.girder_web_frame:web_shear_buckling_coefficient",
            lambda c: web_shear_buckling_coefficient(c["b"], c["a"]) * base(c) * MPA,
        ),
        Member(
            g,
            fs,
            "structural_analysis.girder_web_frame:web_shear_buckling_stress",
            lambda c: (
                web_shear_buckling_stress(WebPanel(c["b"], c["t"], c["a"]), mat(c))
                * MPA
            ),
        ),
        Member(
            g,
            fs,
            "structural_analysis.corrugated_bulkhead:_web_shear_buckling_stress",
            lambda c: corrugated(c) * MPA,
        ),
        Member(
            g,
            fs,
            "structural_analysis.buckling:PlateBucklingAnalyzer.check_plate_buckling[tau_cr]",
            lambda c: check_tau(c) * MPA,
        ),
        Member(
            g,
            fs,
            "calculations.plate_buckling:ElasticBucklingCalculator.calculate_shear_buckling_stress",
            lambda c: ecalc.calculate_shear_buckling_stress(
                c["E"] * MPA, c["nu"], c["t"] / 1e3, c["b"] / 1e3, c["a"] / 1e3
            ),
        ),
        Member(
            g,
            fs,
            "base_solvers.structural.plate_buckling:PlateBuckling.get_elastic_resistance[shear]",
            lambda c: legacy(c)["elastic_resistance_shear_stress"] * MPA,
        ),
        Member(
            g,
            fsd,
            "structural_analysis.panel_buckling:StiffenedPanelBucklingAnalyzer.plate_elastic_reference[fEpt]",
            lambda c: (
                StiffenedPanelBucklingAnalyzer(mat(c)).plate_elastic_reference(
                    panel(c)
                )["fEpt"]
                * MPA
            ),
        ),
        Member(
            g,
            fsa,
            "structural_analysis.abs_panel_buckling:plate_buckling[tau_e]",
            lambda c: (
                None if abs_plate(c) is None else abs_plate(c).shear.elastic * MPA
            ),
        ),
    ]


# ---------------------------------------------------------------------------
# Group 3: tubular section properties
# ---------------------------------------------------------------------------


def section_cases(rng) -> list[dict]:
    cases = []
    for _ in range(N_CASES):
        d = float(rng.uniform(0.05, 2.0))
        t = d / float(rng.uniform(5.0, 100.0))
        cases.append({"D": d, "t": t, "d": d - 2 * t})
    return cases


def _pipesizing(module_name: str):
    import importlib

    cls = importlib.import_module(module_name).PipeSizing

    def run(c):
        obj = object.__new__(cls)
        obj.cfg = {
            "Outer_Pipe": {"Geometry": {"Nominal_OD": c["D"], "Nominal_ID": c["d"]}}
        }
        obj.pipe_section_properties("Outer_Pipe")
        return obj.cfg["Outer_Pipe"]["section_properties"]["pipe"]

    return run


def section_members() -> list[Member]:
    from digitalmodel.drilling_riser import section as dr
    from digitalmodel.infrastructure.base_solvers.marine.pipe_properties import (
        PipeProperties,
    )
    from digitalmodel.installation.pipelay.ils.section import PipeSection as IlsSection
    from digitalmodel.marine_ops.jackup_failure_sequence import member_capacity
    from digitalmodel.code_checks.dnv_os_f101 import plastic_moment_capacity
    from digitalmodel.orcaflex.code_check_engine import APIRP2RDInput, DNVOSF201Input
    from digitalmodel.orcaflex.pipelay_analysis import PipelayPipeProperties
    from digitalmodel.orcaflex.viv_screening import BeamProperties
    from digitalmodel.structural.jacket_topside.member_checks import TubularSection
    from digitalmodel.structural.parachute.frame_model import tube_section_properties
    from digitalmodel.structural.pipe_capacity.custom.API_STD_2RD.APISTD2RDMethods import (
        sectionProperties as std2rd_sp,
    )
    from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F201.dnv_os_f201_lrfd_wsd import (
        plastic_moment_resistance as f201_mp,
    )
    from digitalmodel.structural.stress.vm_stress import PipeGeometry
    from digitalmodel.subsea.catenary_riser.legacy.pipeProperties import (
        sectionProperties as cat_sp,
    )
    from digitalmodel.subsea.connectors.section_properties import PipeSection
    from digitalmodel.subsea.pipeline.calculations.pipe_properties import (
        calculate_section_properties,
    )
    from digitalmodel.subsea.pipeline.global_buckling.models import (
        PipeSection as GbSection,
    )
    from digitalmodel.subsea.structural_checks.api_rp2a import _geometry

    sizing = {
        name: _pipesizing(name)
        for name in (
            "digitalmodel.structural.pipe_capacity.PipeSizing",
            "digitalmodel.structural.pipe_capacity.common.PipeSizing",
            "digitalmodel.structural.pipe_capacity.custom.PipeSizing",
            "digitalmodel.asset_integrity.custom.PipeSizing",
            "digitalmodel.specialized.custom.PipeSizing",
            "digitalmodel.subsea.pipeline.pipe_sizing",
        )
    }

    def marine(c):
        props = {
            "dimensions": {"with_corrosion": {"OD": c["D"], "ID": c["d"]}},
            "material": {"Rho": 7850.0, "E": 207e9, "G": 79.6e9},
        }
        return PipeProperties().get_section_properties({}, props)

    def rp2a(c):
        return _geometry(SimpleNamespace(diameter=c["D"], thickness=c["t"]))

    def gb(c):
        return GbSection.from_dimensions(
            e_modulus_pa=207e9, od_m=c["D"], wt_m=c["t"], submerged_weight_N_m=1.0
        )

    def ils(c):
        return IlsSection(
            outer_diameter_m=c["D"],
            wall_thickness_m=c["t"],
            smys_pa=450e6,
            hardening_exponent=None,
        )

    def f201_exact(c):  # t2 = 0.875 * wall, so pass wall = t / 0.875
        p = DNVOSF201Input(
            outer_diameter=c["D"],
            wall_thickness=c["t"] / 0.875,
            smys=1.0,
            smts=2.0,
            fab_factor=1.0,
        )
        return p.plastic_moment_resistance / p.characteristic_yield

    def rp2rd_input(c):
        return APIRP2RDInput(
            outer_diameter=c["D"], wall_thickness=c["t"], smys=1.0, smts=2.0
        )

    g = "tubular_sections"
    members = [
        Member(
            g,
            "area pi/4(D2-d2)",
            "drilling_riser.section:cross_sectional_area",
            lambda c: dr.cross_sectional_area(c["D"], c["d"]),
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "subsea.connectors.section_properties:PipeSection.area",
            lambda c: PipeSection(c["D"], c["t"]).area,
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "subsea.pipeline.calculations.pipe_properties:calculate_section_properties",
            lambda c: calculate_section_properties(c["D"], c["d"])["A"],
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "parachute.frame_model:tube_section_properties",
            lambda c: (
                tube_section_properties(c["D"] / INCH, c["t"] / INCH)["A"] * INCH**2
            ),
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "jacket_topside.member_checks:TubularSection.cross_sectional_area",
            lambda c: (
                TubularSection(c["D"] / INCH, c["t"] / INCH, 50.0).cross_sectional_area
                * INCH**2
            ),
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "stress.vm_stress:PipeGeometry.cross_sectional_area",
            lambda c: PipeGeometry(c["D"], c["t"]).cross_sectional_area,
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "subsea.structural_checks.api_rp2a:_geometry",
            lambda c: rp2a(c)[0],
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "marine_ops.jackup_failure_sequence:member_capacity",
            lambda c: member_capacity(c["D"], c["t"], 10.0, 2e8, 3e5).area_m2,
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "base_solvers.marine.pipe_properties:PipeProperties.get_section_properties",
            lambda c: marine(c)["A"],
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "subsea.pipeline.global_buckling.models:PipeSection.from_dimensions",
            lambda c: gb(c).area_m2,
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "installation.pipelay.ils.section:PipeSection.steel_area_m2",
            lambda c: ils(c).steel_area_m2,
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "orcaflex.pipelay_analysis:PipelayPipeProperties.steel_area",
            lambda c: (
                PipelayPipeProperties(
                    outer_diameter=c["D"], wall_thickness=c["t"]
                ).steel_area
            ),
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "orcaflex.code_check_engine:APIRP2RDInput.steel_area",
            lambda c: rp2rd_input(c).steel_area,
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "pipe_capacity.custom.API_STD_2RD.APISTD2RDMethods:sectionProperties",
            lambda c: std2rd_sp({"OD": c["D"], "ID": c["d"]})["A"],
        ),
        Member(
            g,
            "area pi/4(D2-d2)",
            "subsea.catenary_riser.legacy.pipeProperties:sectionProperties",
            lambda c: cat_sp({"OD": c["D"], "ID": c["d"]})["A"],
        ),
    ]
    for name, run in sizing.items():
        short = name.removeprefix("digitalmodel.")
        members.append(
            Member(
                g,
                "area pi/4(D2-d2)",
                f"{short}:PipeSizing.pipe_section_properties",
                lambda c, run=run: run(c)["A"],
            )
        )
    members += [
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "drilling_riser.section:moment_of_inertia",
            lambda c: dr.moment_of_inertia(c["D"], c["d"]),
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "subsea.connectors.section_properties:PipeSection.moment_of_inertia",
            lambda c: PipeSection(c["D"], c["t"]).moment_of_inertia,
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "subsea.pipeline.calculations.pipe_properties:calculate_section_properties",
            lambda c: calculate_section_properties(c["D"], c["d"])["I"],
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "parachute.frame_model:tube_section_properties",
            lambda c: (
                tube_section_properties(c["D"] / INCH, c["t"] / INCH)["I"] * INCH**4
            ),
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "jacket_topside.member_checks:TubularSection.moment_of_inertia",
            lambda c: (
                TubularSection(c["D"] / INCH, c["t"] / INCH, 50.0).moment_of_inertia
                * INCH**4
            ),
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "stress.vm_stress:PipeGeometry.moment_of_inertia",
            lambda c: PipeGeometry(c["D"], c["t"]).moment_of_inertia,
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "subsea.structural_checks.api_rp2a:_geometry",
            lambda c: rp2a(c)[1],
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "marine_ops.jackup_failure_sequence:member_capacity",
            lambda c: member_capacity(c["D"], c["t"], 10.0, 2e8, 3e5).second_moment_m4,
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "base_solvers.marine.pipe_properties:PipeProperties.get_section_properties",
            lambda c: marine(c)["I"],
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "subsea.pipeline.global_buckling.models:PipeSection.from_dimensions",
            lambda c: gb(c).inertia_m4,
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "installation.pipelay.ils.section:PipeSection.second_moment_m4",
            lambda c: ils(c).second_moment_m4,
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "orcaflex.pipelay_analysis:PipelayPipeProperties.moment_of_inertia",
            lambda c: (
                PipelayPipeProperties(
                    outer_diameter=c["D"], wall_thickness=c["t"]
                ).moment_of_inertia
            ),
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "orcaflex.viv_screening:BeamProperties.moment_of_inertia",
            lambda c: (
                BeamProperties(
                    outer_diameter=c["D"], inner_diameter=c["d"]
                ).moment_of_inertia
            ),
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "pipe_capacity.custom.API_STD_2RD.APISTD2RDMethods:sectionProperties",
            lambda c: std2rd_sp({"OD": c["D"], "ID": c["d"]})["I"],
        ),
        Member(
            g,
            "second_moment pi/64(D4-d4)",
            "subsea.catenary_riser.legacy.pipeProperties:sectionProperties",
            lambda c: cat_sp({"OD": c["D"], "ID": c["d"]})["I"],
        ),
    ]
    for name, run in sizing.items():
        short = name.removeprefix("digitalmodel.")
        members.append(
            Member(
                g,
                "second_moment pi/64(D4-d4)",
                f"{short}:PipeSizing.pipe_section_properties",
                lambda c, run=run: run(c)["I"],
            )
        )
    members += [
        Member(
            g,
            "polar_moment pi/32(D4-d4)",
            "drilling_riser.section:polar_moment_of_inertia",
            lambda c: dr.polar_moment_of_inertia(c["D"], c["d"]),
        ),
        Member(
            g,
            "polar_moment pi/32(D4-d4)",
            "base_solvers.marine.pipe_properties:PipeProperties.get_section_properties",
            lambda c: marine(c)["J"],
        ),
    ]
    for name, run in sizing.items():
        short = name.removeprefix("digitalmodel.")
        members.append(
            Member(
                g,
                "polar_moment pi/32(D4-d4)",
                f"{short}:PipeSizing.pipe_section_properties",
                lambda c, run=run: run(c)["J"],
            )
        )
    members += [
        Member(
            g,
            "elastic_modulus 2I/D",
            "subsea.connectors.section_properties:PipeSection.section_modulus",
            lambda c: PipeSection(c["D"], c["t"]).section_modulus,
        ),
        Member(
            g,
            "elastic_modulus 2I/D",
            "parachute.frame_model:tube_section_properties",
            lambda c: (
                tube_section_properties(c["D"] / INCH, c["t"] / INCH)["S"] * INCH**3
            ),
        ),
        Member(
            g,
            "elastic_modulus 2I/D",
            "jacket_topside.member_checks:TubularSection.section_modulus",
            lambda c: (
                TubularSection(c["D"] / INCH, c["t"] / INCH, 50.0).section_modulus
                * INCH**3
            ),
        ),
        Member(
            g,
            "elastic_modulus 2I/D",
            "stress.vm_stress:PipeGeometry.section_modulus",
            lambda c: PipeGeometry(c["D"], c["t"]).section_modulus,
        ),
        Member(
            g,
            "elastic_modulus 2I/D",
            "subsea.structural_checks.api_rp2a:_geometry",
            lambda c: rp2a(c)[2],
        ),
        Member(
            g,
            "radius_of_gyration sqrt(I/A)",
            "jacket_topside.member_checks:TubularSection.radius_of_gyration",
            lambda c: (
                TubularSection(c["D"] / INCH, c["t"] / INCH, 50.0).radius_of_gyration
                * INCH
            ),
        ),
        Member(
            g,
            "radius_of_gyration sqrt(I/A)",
            "parachute.frame_model:tube_section_properties",
            lambda c: tube_section_properties(c["D"] / INCH, c["t"] / INCH)["r"] * INCH,
        ),
        Member(
            g,
            "plastic_modulus (D3-d3)/6",
            "orcaflex.code_check_engine:DNVOSF201Input.plastic_moment_resistance",
            f201_exact,
        ),
        Member(
            g,
            "plastic_modulus (D3-d3)/6",
            "orcaflex.code_check_engine:APIRP2RDInput.plastic_moment",
            lambda c: rp2rd_input(c).plastic_moment,
        ),
        Member(
            g,
            "plastic_modulus thin-wall (D-t)2t",
            "code_checks.dnv_os_f101:plastic_moment_capacity",
            lambda c: plastic_moment_capacity(c["D"], c["t"], 1.0),
        ),
        Member(
            g,
            "plastic_modulus thin-wall (D-t)2t",
            "pipe_capacity.custom.DNV_OS_F201.dnv_os_f201_lrfd_wsd:plastic_moment_resistance",
            lambda c: f201_mp(c["D"], c["t"], 1.0, 1.0),
        ),
    ]
    return members


# ---------------------------------------------------------------------------
# Runner
# ---------------------------------------------------------------------------


def _cross_reference(group: str, formula: str) -> str | None:
    """Base formula a variant's canonical member is compared against (size of the variant)."""
    if group == "hoop" and formula != "thin_wall_OD pD/2t":
        return "thin_wall_OD pD/2t"
    if group == "column_buckling" and formula.startswith("euler_allowable"):
        return "euler_load pi2EI/(KL)2"
    if (
        group == "plate_buckling"
        and formula.startswith("longitudinal")
        and "classical" not in formula
    ):
        return "longitudinal classical min_m k"
    if (
        group == "plate_buckling"
        and formula.startswith("shear")
        and "classical" not in formula
    ):
        return "shear classical k_tau (both a/b branches)"
    if group == "tubular_sections" and formula.startswith("plastic_modulus thin"):
        return "plastic_modulus (D3-d3)/6"
    return None


def run_group(group_cases, members, writer, summary):
    by_formula: dict[str, list[Member]] = defaultdict(list)
    for m in members:
        by_formula[m.formula].append(m)
    values = {(m.formula, m.name): [m.fn(c) for c in group_cases] for m in members}
    group = members[0].group
    for formula, fms in by_formula.items():
        for m in fms:
            if m is fms[0]:
                cross = _cross_reference(group, formula)
                ref_member = by_formula[cross][0] if cross else None
            else:
                ref_member = fms[0]
            worst = (0.0, None)
            for i in range(N_CASES):
                v = values[(m.formula, m.name)][i]
                if ref_member is None:
                    writer.writerow([group, formula, m.name, i, _fmt(v), "", ""])
                    continue
                r = values[(ref_member.formula, ref_member.name)][i]
                rd = None if v is None or r is None else _rel(v, r)
                writer.writerow(
                    [group, formula, m.name, i, _fmt(v), ref_member.name, _fmt(rd)]
                )
                if rd is not None and abs(rd) >= abs(worst[0]):
                    worst = (rd, i)
            if ref_member is not None:
                kind = "variant" if m is fms[0] else "same-variant"
                summary.append(
                    (group, formula, m.name, ref_member.name, worst[0], worst[1], kind)
                )
    return values


def _fmt(v):
    return "" if v is None else repr(float(v))


def main() -> int:
    rng = np.random.default_rng(SEED)
    groups = [
        (hoop_cases(rng), hoop_members()),
        (vm_cases(rng), vm_members()),
        (column_cases(rng), column_members()),
        (plate_cases(rng), plate_members()),
        (section_cases(rng), section_members()),
    ]
    OUT.parent.mkdir(parents=True, exist_ok=True)
    summary: list[tuple] = []
    with OUT.open("w", newline="") as fh:
        writer = csv.writer(fh, lineterminator="\n")
        writer.writerow(
            [
                "group",
                "formula",
                "member",
                "case",
                "value",
                "reference_member",
                "rel_diff",
            ]
        )
        hoop_values = None
        for cases, members in groups:
            vals = run_group(cases, members, writer, summary)
            if members[0].group == "hoop":
                hoop_values = (cases, members, vals)
    print(f"wrote {OUT.relative_to(REPO)}")
    print(
        "max |rel diff| per member pair (group | formula | member vs reference | rel_diff @case)"
    )
    for group, formula, name, ref, worst, case, kind in summary:
        flag = (
            "  <-- beyond 1e-9" if kind == "same-variant" and abs(worst) > 1e-9 else ""
        )
        print(
            f"[{kind}] {group} | {formula} | {name} vs {ref} | {worst:+.3e} @case {case}{flag}"
        )
    # Cross-variant analytic check for hoop stress.
    cases, members, vals = hoop_values
    print("hoop variants: max |value/(analytic ratio * pD/2t) - 1|")
    for m in members:
        worst = max(
            abs(
                vals[(m.formula, m.name)][i]
                / (hoop_analytic_ratio(m.formula, c) * c["p"] * c["D"] / (2 * c["t"]))
                - 1
            )
            for i, c in enumerate(cases)
        )
        print(f"hoop | {m.formula} | {m.name} | {worst:.3e}")
    return 0


if __name__ == "__main__":
    _status = main()
    from _split import split_by_group

    split_by_group(OUT)
    sys.exit(_status)
