"""Duplicate-engine agreement: hoop/von Mises stress, column/plate buckling, tubular sections.

One test per group. Members of one formula variant agree to 1e-9 relative.
Different variants are tied by their exact analytic ratio or must state the
variant they use. Audit: scripts/audits/duplicate_engines/stress_buckling_sections.py.
"""

from __future__ import annotations

import importlib
import inspect
import math
from decimal import Decimal
from types import SimpleNamespace

import pytest

INCH = 0.0254
PSI = 6894.757293168361
KSI = 1000.0 * PSI
REL = 1e-9

# (OD m, wall m, pressure Pa)
HOOP_CASES = [
    (0.2731, 0.0254, 34.5e6),
    (0.508, 0.0127, 15e6),
    (1.2, 0.03, 5e6),
    (0.1683, 0.0143, 50e6),
]
# (sx, sy, sz, txy, tyz, tzx) Pa
VM_CASES = [
    (250e6, -80e6, 30e6, 45e6, -12e6, 7e6),
    (-310e6, 120e6, -40e6, -90e6, 60e6, 0.0),
    (0.0, 0.0, 0.0, 150e6, 0.0, 0.0),
    (400e6, 400e6, 400e6, 0.0, 0.0, 0.0),
]
# plate (b loaded-edge width mm, a length mm, t mm, E MPa); include a < b
PLATE_CASES = [
    (600.0, 2400.0, 12.0, 206000.0),
    (800.0, 1360.0, 15.0, 210000.0),
    (700.0, 420.0, 10.0, 206000.0),
    (900.0, 450.0, 20.0, 210000.0),
]
# tubular (OD m, wall m)
SECTION_CASES = [(0.2731, 0.0254), (0.508, 0.0127), (1.524, 0.0508), (0.0603, 0.0055)]


def _agree(values: dict[str, float], rel: float = REL) -> None:
    ref_name, ref = next(iter(values.items()))
    for name, value in values.items():
        assert value == pytest.approx(ref, rel=rel, abs=0.0), (
            f"{name} differs from {ref_name}"
        )


def test_hoop_and_von_mises_members_agree():
    from digitalmodel.ansys.cylinder_results import von_mises as ansys_vm
    from digitalmodel.asset_integrity import cylinder_pressure_limits as cpl
    from digitalmodel.asset_integrity.pipeline_skill import _hoop_stress_mpa
    from digitalmodel.fatigue.multiaxial_fatigue import StressState as FatigueState
    from digitalmodel.fatigue.multiaxial_fatigue import von_mises_equivalent
    from digitalmodel.infrastructure.base_solvers.structural.utils.post_processing import (
        compute_von_mises,
    )
    from digitalmodel.solvers.calculix.result_parser import _von_mises as ccx_vm
    from digitalmodel.structural.jacket_topside.hydrostatic_checks import hoop_stress
    from digitalmodel.structural.parachute.member_check import von_mises_tube
    from digitalmodel.structural.stress import pipe_wall_stress as pws
    from digitalmodel.structural.stress.vm_stress import (
        MaterialProperties as VmMaterial,
    )
    from digitalmodel.structural.stress.vm_stress import (
        PipeGeometry,
        PipeStressAnalyzer,
        calculate_vm_stress,
    )
    from digitalmodel.structural.structural_analysis.models import (
        MaterialProperties,
        StressState,
    )
    from digitalmodel.structural.structural_analysis.panel_buckling import (
        StiffenedPanelBucklingAnalyzer,
    )
    from digitalmodel.structural.structural_analysis.stress_calculator import (
        StressCalculator,
    )
    from digitalmodel.well.tubulars.design_envelope import (
        compute_hoop_stress,
        compute_vme_stress,
    )

    calc = StressCalculator(MaterialProperties(355, 510, 210000, 0.3, 7850))
    vm_mat = VmMaterial(
        yield_strength=450e6,
        ultimate_strength=535e6,
        elastic_modulus=207e9,
        poisson_ratio=0.3,
    )
    for d, t, p in HOOP_CASES:
        ri, ro = d / 2 - t, d / 2
        od_thin = p * d / (2 * t)
        _agree(
            {
                "hydrostatic_checks.hoop_stress": hoop_stress(
                    p / KSI, d / INCH, t / INCH
                )
                * KSI,
                "pipeline_skill._hoop_stress_mpa": _hoop_stress_mpa(
                    p / 1e6, d * 1e3, t * 1e3
                )
                * 1e6,
            }
        )
        id_thin = {
            "StressCalculator.hoop_stress": calc.hoop_stress(p / 1e6, ri, t) * 1e6,
            "PipeStressAnalyzer": PipeStressAnalyzer(
                PipeGeometry(d, t), vm_mat
            ).calculate_pressure_stresses(p, 0.0)["circumferential"],
        }
        _agree(id_thin)
        limits = cpl.hoop_pressure_limits(
            cpl.CylinderPressureInputs(
                inner_radius_m=ri,
                wall_thickness_m=t,
                pressure_pa=p,
                allowable_stress_pa=1e12,
                joint_efficiency_ratio=1.0,
                supplemental_thickness_m=0.0,
                longitudinal_pressure_coefficient_ratio=0.4,
            )
        )
        lame = pws.pipe_pressure_factors(
            pws.PipeWallStressInput(ro, ri, 0.0, p, 0, 0, 0, 0), 0.0
        )
        # Different variants: exact analytic ratio to the thin-wall OD value pD/2t.
        variants = {
            "ID thin wall": (id_thin["StressCalculator.hoop_stress"], (d - 2 * t) / d),
            "mean diameter": (
                compute_hoop_stress(p / PSI, d / INCH, (d - 2 * t) / INCH) * PSI,
                (d - t) / d,
            ),
            "Lame inner": (
                p * lame.hoop_multiplier,
                (ro**2 + ri**2) / (ro**2 - ri**2) * 2 * t / d,
            ),
            "ASME UG-27": (
                limits.rational_required_allowable_stress_pa,
                (ri + 0.6 * t) / t * 2 * t / d,
            ),
            "API 579 log": (
                limits.thick_required_allowable_stress_pa,
                2 * t / d / math.log1p(t / ri),
            ),
        }
        for name, (value, ratio) in variants.items():
            assert value == pytest.approx(ratio * od_thin, rel=REL), name
    # The inner-radius members state their variant.
    for fn in (
        StressCalculator.hoop_stress,
        PipeStressAnalyzer.calculate_pressure_stresses,
    ):
        assert "r_i / t" in inspect.getdoc(fn)

    for sx, sy, sz, txy, tyz, tzx in VM_CASES:
        full = calculate_vm_stress(sx, sy, sz, txy, tyz, tzx)
        _agree(
            {
                "calculate_vm_stress": full,
                "StressState.von_mises": float(
                    StressState(sx, sy, sz, txy, tzx, tyz).von_mises()
                ),
                "compute_von_mises": float(
                    compute_von_mises(sx, sy, sz, txy, tyz, tzx)
                ),
                "calculix._von_mises": ccx_vm(sx, sy, sz, txy, tyz, tzx),
            }
        )
        # The fatigue member reports to 0.001 MPa by design (DNV-RP-C203 Eq. 4.8).
        fat = von_mises_equivalent(
            FatigueState(
                sigma_x=sx / 1e6,
                sigma_y=sy / 1e6,
                sigma_z=sz / 1e6,
                tau_xy=txy / 1e6,
                tau_yz=tyz / 1e6,
                tau_xz=tzx / 1e6,
            )
        )
        assert fat.equivalent_stress_range == pytest.approx(full / 1e6, abs=5e-4)
        _agree(
            {
                "calculate_vm_stress[txy]": calculate_vm_stress(sx, sy, sz, txy),
                "ansys von_mises": float(
                    ansys_vm(*(Decimal(repr(v / 1e6)) for v in (sx, sy, sz, txy)))
                )
                * 1e6,
            }
        )
        _agree(
            {
                "calculate_vm_stress[plane]": calculate_vm_stress(sx, sy, 0.0, txy),
                "panel_buckling._von_mises": StiffenedPanelBucklingAnalyzer._von_mises(
                    sx, sy, txy
                ),
                "compute_vme_stress": compute_vme_stress(sx / PSI, sy / PSI, txy / PSI)
                * PSI,
            }
        )
        _agree(
            {
                "calculate_vm_stress[uniaxial]": calculate_vm_stress(sx, 0.0, 0.0, txy),
                "von_mises_tube": von_mises_tube(sx / PSI, 0.0, txy / PSI) * PSI,
            }
        )


def test_column_and_plate_buckling_members_agree():
    from digitalmodel.infrastructure.base_solvers.structural.plate_buckling import (
        PlateBuckling as LegacyPlate,
    )
    from digitalmodel.infrastructure.calculations.plate_buckling import (
        ElasticBucklingCalculator,
    )
    from digitalmodel.marine_ops.jackup_failure_sequence import member_capacity
    from digitalmodel.riser.effective_tension import Pipe, buckling_screen
    from digitalmodel.structural.fe.elastic_buckling_workflow import (
        _euler_reference_load,
    )
    from digitalmodel.structural.plate_capacity.elastic_buckling import (
        square_plate_elastic_buckling_stress,
    )
    from digitalmodel.structural.plate_capacity.perry_robertson import (
        perry_robertson_strength_ratio,
    )
    from digitalmodel.structural.structural_analysis import corrugated_bulkhead as cb
    from digitalmodel.structural.structural_analysis.abs_panel_buckling import _stresses
    from digitalmodel.structural.structural_analysis.buckling import (
        ColumnBucklingAnalyzer,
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
    )

    mc = importlib.import_module("digitalmodel.structural.jacket_topside.member_checks")

    # Euler load, pi^2 E I / (K L)^2 (N), on tubular columns.
    for d, t, e, k, length in [
        (0.762, 0.019, 207e9, 1.0, 20.0),
        (1.2, 0.025, 200e9, 0.8, 35.0),
        (0.3239, 0.0127, 210e9, 2.0, 6.0),
    ]:
        di = d - 2 * t
        inertia, area = math.pi / 64 * (d**4 - di**4), math.pi / 4 * (d**2 - di**2)
        mat = MaterialProperties(355, 510, e / 1e6, 0.3, 7850)
        euler = ColumnBucklingAnalyzer(mat).euler_buckling_load(
            inertia * 1e12, k * length * 1e3
        )
        model = SimpleNamespace(elements=[SimpleNamespace(E=e, I=inertia, L=length)])
        _agree(
            {
                "ColumnBucklingAnalyzer.euler_buckling_load": euler,
                "_euler_reference_load": _euler_reference_load(
                    {"reference": {"length": length, "effective_length_factor": k}},
                    model,
                ),
                "jackup member_capacity": member_capacity(
                    d, t, k * length, e / 1e3, 1e30
                ).axial_capacity_kn
                * 1e3,
                "riser buckling_screen": buckling_screen(
                    Pipe(di, d),
                    effective_tension_n=0.0,
                    youngs_modulus_pa=e,
                    conduit_id_m=2 * d,
                    effective_length_m=k * length,
                    helical_pitch_m=length,
                ).sinusoidal_critical_n,
            }
        )
        # API RP 2A-WSD F'e is the Euler stress divided by 23/12.
        slender = k * length / math.sqrt(inertia / area)
        assert mc._euler_fe(e / KSI, slender) * KSI * area == pytest.approx(
            euler * 12 / 23, rel=REL
        )

    # Johnson-Ostenfeld (= AISC/API RP 2A-WSD parabola before its safety factor).
    fy = 355.0
    for se in (100.0, 177.5, 250.0, 900.0):
        jo = PlateBucklingAnalyzer(
            MaterialProperties(fy, 510, 210000, 0.3, 7850)
        ).johnson_ostenfeld(se)
        assert _stresses(se, fy).critical == pytest.approx(jo, rel=REL)
        e_ksi, fy_ksi = 210000.0 / 6.894757293168361, fy / 6.894757293168361
        slenderness = math.pi * math.sqrt(210000.0 / se)
        r = math.sqrt((40.0**2 + 38.0**2) / 16)
        sec = mc.TubularSection(
            40.0, 1.0, fy_ksi, e_ksi, effective_length=slenderness * r
        )
        cc = math.sqrt(2 * math.pi**2 * e_ksi / fy_ksi)
        q = sec.slenderness_ratio / cc
        fs = 5 / 3 + 3 * q / 8 - q**3 / 8 if q < 1 else 23 / 12
        assert mc._allowable_compression(sec) * fs * 6.894757293168361 == pytest.approx(
            jo, rel=REL
        )

    # Perry-Robertson family: EC3 chi, DNV-RP-C201 fk/fr, Perry-Robertson ratio.
    for lam, curve, alpha in [
        (0.5, "a", 0.21),
        (1.0, "b", 0.34),
        (1.7, "c", 0.49),
        (2.4, "d", 0.76),
    ]:
        _agree(
            {
                "perry_robertson_strength_ratio": perry_robertson_strength_ratio(
                    reduced_slenderness=lam, imperfection_parameter=alpha * (lam - 0.2)
                ),
                "EC3 reduction_factor": ColumnBucklingAnalyzer(
                    MaterialProperties(355, 510, 210000, 0.3, 7850)
                ).reduction_factor(lam, curve),
                "DNV _column_strength": StiffenedPanelBucklingAnalyzer._column_strength(
                    355.0, 355.0 / lam**2, (alpha - 0.34) / 0.08, 1.0
                )["fk"]
                / 355.0,
            }
        )

    # Plate buckling, simply supported, elastic (huge yield leaves J-O inactive).
    ecalc = ElasticBucklingCalculator()
    legacy = LegacyPlate()
    for b, a, t, e in PLATE_CASES:
        mat = MaterialProperties(1e12, 2e12, e, 0.3, 7850)
        base = math.pi**2 * e / (12 * (1 - 0.3**2)) * (t / b) ** 2
        props = {"s/l": b / a, "t/s": t / b, "young_modulus": e, "poisson_ratio": 0.3}
        res = legacy.get_elastic_resistance(
            {},
            props,
            legacy.get_buckling_coefficient({"buckling_coefficient": 4.0}, props),
        )
        # Longitudinal, k = 4 variant.
        k4 = square_plate_elastic_buckling_stress(
            youngs_modulus=e, poisson_ratio=0.3, thickness=t, side_length=b
        )
        assert ecalc.calculate_longitudinal_buckling_stress(
            e * 1e6, 0.3, t / 1e3, b / 1e3, a / 1e3
        ) == pytest.approx(k4 * 1e6, rel=REL)
        assert res["elastic_resistance_longtudinal_stress"] == pytest.approx(
            k4, abs=0.05
        )  # reported to 0.1 MPa
        # Shear, classical k_tau with both a/b branches.
        geom = cb.CorrugatedBulkheadGeometry(
            flange_width_mm=800.0,
            web_width_mm=b,
            thickness_mm=t,
            corrugation_angle_deg=60.0,
            span_mm=a,
        )
        util = (
            PlateBucklingAnalyzer(mat)
            .check_plate_buckling(PlateGeometry(a, b, t), 0.0, tau=1.0, gamma_m=1.0)
            .utilization
        )
        tau_e = web_shear_buckling_coefficient(b, a) * base
        _agree(
            {
                "girder web_shear_buckling_coefficient": tau_e,
                "girder web_shear_buckling_stress": web_shear_buckling_stress(
                    WebPanel(b, t, a), mat
                ),
                "corrugated _web_shear_buckling_stress": cb._web_shear_buckling_stress(
                    geom, mat
                ),
                "PlateBucklingAnalyzer.check_plate_buckling": 1.0 / math.sqrt(util),
                "ElasticBucklingCalculator.shear": ecalc.calculate_shear_buckling_stress(
                    e * 1e6, 0.3, t / 1e3, b / 1e3, a / 1e3
                )
                / 1e6,
            }
        )
        # Legacy cfg engine reports k to 0.01 and the stress to 0.01 MPa.
        assert res["elastic_resistance_shear_stress"] == pytest.approx(tau_e, rel=2e-3)
    # Members using k = 4 state it.
    assert "k = 4" in inspect.getdoc(PlateBucklingAnalyzer.elastic_buckling_stress)
    assert "k = 4" in inspect.getdoc(
        ElasticBucklingCalculator.calculate_longitudinal_buckling_stress
    )


def test_tubular_section_members_agree():
    from digitalmodel.code_checks.dnv_os_f101 import plastic_moment_capacity
    from digitalmodel.drilling_riser import section as dr
    from digitalmodel.infrastructure.base_solvers.marine.pipe_properties import (
        PipeProperties,
    )
    from digitalmodel.marine_ops.jackup_failure_sequence import member_capacity
    from digitalmodel.orcaflex.code_check_engine import DNVOSF201Input
    from digitalmodel.structural.jacket_topside.member_checks import TubularSection
    from digitalmodel.structural.parachute.frame_model import tube_section_properties
    from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F201.dnv_os_f201_lrfd_wsd import (
        plastic_moment_resistance as f201_mp,
    )
    from digitalmodel.structural.stress.vm_stress import PipeGeometry
    from digitalmodel.subsea.connectors.section_properties import PipeSection
    from digitalmodel.subsea.pipeline.calculations.pipe_properties import (
        calculate_section_properties,
    )
    from digitalmodel.subsea.pipeline.global_buckling.models import (
        PipeSection as GbSection,
    )
    from digitalmodel.subsea.structural_checks.api_rp2a import _geometry

    sizing_modules = [
        "digitalmodel.structural.pipe_capacity.PipeSizing",
        "digitalmodel.structural.pipe_capacity.common.PipeSizing",
        "digitalmodel.structural.pipe_capacity.custom.PipeSizing",
        "digitalmodel.asset_integrity.custom.PipeSizing",
        "digitalmodel.specialized.custom.PipeSizing",
        "digitalmodel.subsea.pipeline.pipe_sizing",
    ]
    for d, t in SECTION_CASES:
        di = d - 2 * t
        sizing = {}
        for name in sizing_modules:
            obj = object.__new__(importlib.import_module(name).PipeSizing)
            obj.cfg = {"P": {"Geometry": {"Nominal_OD": d, "Nominal_ID": di}}}
            obj.pipe_section_properties("P")
            sizing[name] = obj.cfg["P"]["section_properties"]["pipe"]
        marine = PipeProperties().get_section_properties(
            {},
            {
                "dimensions": {"with_corrosion": {"OD": d, "ID": di}},
                "material": {"Rho": 7850.0, "E": 207e9, "G": 79.6e9},
            },
        )
        tube_in = tube_section_properties(d / INCH, t / INCH)
        tub = TubularSection(d / INCH, t / INCH, 50.0)
        rp2a = _geometry(SimpleNamespace(diameter=d, thickness=t))
        gb = GbSection.from_dimensions(
            e_modulus_pa=207e9, od_m=d, wt_m=t, submerged_weight_N_m=1.0
        )
        jack = member_capacity(d, t, 10.0, 2e8, 3e5)
        _agree(
            {
                "drilling_riser.section.cross_sectional_area": dr.cross_sectional_area(
                    d, di
                ),
                "PipeSection.area": PipeSection(d, t).area,
                "calculate_section_properties": calculate_section_properties(d, di)[
                    "A"
                ],
                "tube_section_properties": tube_in["A"] * INCH**2,
                "TubularSection": tub.cross_sectional_area * INCH**2,
                "PipeGeometry": PipeGeometry(d, t).cross_sectional_area,
                "api_rp2a._geometry": rp2a[0],
                "jackup member_capacity": jack.area_m2,
                "marine PipeProperties": marine["A"],
                "global_buckling PipeSection": gb.area_m2,
                **{f"{n}:A": v["A"] for n, v in sizing.items()},
            }
        )
        _agree(
            {
                "drilling_riser.section.moment_of_inertia": dr.moment_of_inertia(d, di),
                "PipeSection.moment_of_inertia": PipeSection(d, t).moment_of_inertia,
                "calculate_section_properties": calculate_section_properties(d, di)[
                    "I"
                ],
                "tube_section_properties": tube_in["I"] * INCH**4,
                "TubularSection": tub.moment_of_inertia * INCH**4,
                "PipeGeometry": PipeGeometry(d, t).moment_of_inertia,
                "api_rp2a._geometry": rp2a[1],
                "jackup member_capacity": jack.second_moment_m4,
                "marine PipeProperties": marine["I"],
                "global_buckling PipeSection": gb.inertia_m4,
                **{f"{n}:I": v["I"] for n, v in sizing.items()},
            }
        )
        _agree(
            {
                "drilling_riser.section.polar_moment_of_inertia": dr.polar_moment_of_inertia(
                    d, di
                ),
                "marine PipeProperties": marine["J"],
                **{f"{n}:J": v["J"] for n, v in sizing.items()},
            }
        )
        _agree(
            {
                "PipeSection.section_modulus": PipeSection(d, t).section_modulus,
                "tube_section_properties": tube_in["S"] * INCH**3,
                "TubularSection": tub.section_modulus * INCH**3,
                "PipeGeometry": PipeGeometry(d, t).section_modulus,
                "api_rp2a._geometry": rp2a[2],
            }
        )
        _agree(
            {
                "TubularSection.radius_of_gyration": tub.radius_of_gyration,
                "tube_section_properties": tube_in["r"],
            }
        )
        # Plastic modulus: exact (D^3 - d^3)/6 members agree.
        f201 = DNVOSF201Input(
            outer_diameter=d,
            wall_thickness=t / 0.875,
            smys=1.0,
            smts=2.0,
            fab_factor=1.0,
        )
        exact = (d**3 - di**3) / 6
        _agree(
            {
                "exact (D^3-d^3)/6": exact,
                "DNVOSF201Input.plastic_moment_resistance": f201.plastic_moment_resistance
                / f201.characteristic_yield,
            }
        )
        # APIRP2RDInput.plastic_moment uses t(D^2 + d^2)/4, half the exact value
        # (lower capacity). It has no caller; correcting it changes the source
        # fingerprint of two committed atlases, so it is listed as open in
        # docs/audits/duplicate-engines-2026-12-20.md and not compared here.
        # Thin-wall variant (D - t)^2 t (DNV-OS-F101/F201 form) differs from exact by t^3/3.
        thin = plastic_moment_capacity(d, t, 1.0)
        assert f201_mp(d, t, 1.0, 1.0) == pytest.approx(thin, rel=REL)
        assert thin == pytest.approx(exact - t**3 / 3, rel=REL)
