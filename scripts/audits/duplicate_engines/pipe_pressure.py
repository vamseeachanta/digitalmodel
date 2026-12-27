"""Duplicate-engine audit: burst, collapse and propagation buckling pressure.

Runs every implementation of each pipe pressure formula found in
``src/digitalmodel`` on the same 50 deterministic cases, adapted to one SI
signature (diameter and wall in m, strengths and pressures in MPa), and writes
``docs/audits/duplicate-engines-2026-12-20/pipe_pressure.csv`` with one row per
member and case. Members are compared only with the reference member of the
formula they claim; the summary prints the largest relative difference of
each member against that reference.

Run: ``uv run python scripts/audits/duplicate_engines/pipe_pressure.py``.

Input adaptation, per member (the formula is unchanged):
- DNV members that apply alpha_U = 0.96 themselves get SMYS and SMTS; the
  others get f_y = 0.96 SMYS and f_u = 0.96 SMTS.
- Members that work in Pa get inputs times 1e6 and outputs divided by 1e6.
- Members without a fabrication-factor input get SMYS (or f_y) times
  alpha_fab where the formula multiplies the yield strength by it.
- Object-style classes get a minimal configuration with all design factors
  set to 1 so that the characteristic pressure is returned.
"""

from __future__ import annotations

import csv
import importlib.util
import random
import warnings
from collections import OrderedDict
from pathlib import Path

REPO = Path(__file__).resolve().parents[3]
OUT = REPO / "docs" / "audits" / "duplicate-engines-2026-12-20" / "pipe_pressure.csv"

SEED = 20261220
N_CASES = 50
ALPHA_U = 0.96
F0 = 0.005
NU = 0.3
#: 30e6 psi, the fixed modulus of riser_joint_ffs, so that member can join.
E_MPA = 30.0e6 * 6.894757293168361e-3
MPA_TO_PSI = 1.0 / 6.894757293168361e-3
M_TO_IN = 1.0 / 0.0254
# API 5L PSL2 grade pairs (SMYS, SMTS) in MPa.
GRADES = [
    (245, 415),
    (290, 415),
    (320, 435),
    (360, 460),
    (390, 490),
    (415, 520),
    (450, 535),
    (485, 570),
    (555, 625),
]
FABRICATION = [("seamless", 1.00), ("erw", 0.93), ("uoe", 0.85)]


def make_cases(n: int = N_CASES, seed: int = SEED) -> list[dict]:
    """Deterministic cases: D/t from 10 to 50, SMYS 245 to 555 MPa."""
    rng = random.Random(seed)
    cases = []
    for i in range(n):
        d_over_t = 10.0 + 40.0 * i / (n - 1)
        D = rng.uniform(0.1683, 0.9144)
        smys, smts = rng.choice(GRADES)
        fab, alpha_fab = rng.choice(FABRICATION)
        cases.append(
            {
                "case": i,
                "D": D,
                "t": D / d_over_t,
                "smys": float(smys),
                "smts": float(smts),
                "fab": fab,
                "alpha_fab": alpha_fab,
                "E": E_MPA,
                "nu": NU,
                "f0": F0,
            }
        )
    return cases


# ---------------------------------------------------------------------------
# Imports of the members
# ---------------------------------------------------------------------------
from digitalmodel.code_checks import dnv_os_f101 as cc  # noqa: E402
from digitalmodel.subsea.pipeline import pipeline_pressure as pp  # noqa: E402
from digitalmodel.subsea.pipeline import pipeline_pressure_dnv as ppd  # noqa: E402
from digitalmodel.subsea.pipeline import pipeline_pressure_workflow as ppw  # noqa: E402
from digitalmodel.subsea.pipeline.calculations.stress_calculations import (  # noqa: E402
    APISTD2RDCalculations,
)
from digitalmodel.structural.analysis import wall_thickness as wt  # noqa: E402
from digitalmodel.structural.analysis.wall_thickness_codes.api_rp_1111 import (  # noqa: E402
    ApiRp1111Strategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.api_rp_2rd import (  # noqa: E402
    ApiRp2rdStrategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.api_std_2rd import (  # noqa: E402
    ApiStd2rdStrategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.asme_b31_4 import (  # noqa: E402
    AsmeB314Strategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.asme_b31_8 import (  # noqa: E402
    AsmeB318Strategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import (  # noqa: E402
    DnvStF101Strategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f201 import (  # noqa: E402
    DnvStF201Strategy,
    _F201CollapseStrategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.iso_13623 import (  # noqa: E402
    Iso13623Strategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.pd_8010_2 import (  # noqa: E402
    Pd80102Strategy,
)
from digitalmodel.structural.pipe_capacity import burst_regime as br  # noqa: E402
from digitalmodel.structural.pipe_capacity.custom import PipeCapacity as pc_custom  # noqa: E402
from digitalmodel.structural.pipe_capacity.common import PipeCapacity as pc_common  # noqa: E402
from digitalmodel.asset_integrity.custom import PipeCapacity as pc_asset  # noqa: E402
from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101 import RigidPipe as rp  # noqa: E402
from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F201 import (  # noqa: E402
    dnv_os_f201_lrfd_wsd as f201,
)
from digitalmodel.structural.pipe_capacity.custom.API_STD_2RD import (  # noqa: E402
    APISTD2RDMethods as legacy_2rd,
)
from digitalmodel.asset_integrity import riser_joint_ffs as rjf  # noqa: E402
from digitalmodel.drilling_riser.postprocess import pressure as drp  # noqa: E402

# The package re-exports a ``casing`` function; take the module itself.
casing = importlib.import_module("digitalmodel.well.tubulars.casing")


def _load_file(name: str, relative: str):
    spec = importlib.util.spec_from_file_location(name, REPO / relative)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


legacy_2rd_burst = _load_file(
    "legacy_2rd_burst_copy",
    "src/digitalmodel/structural/pipe_capacity/custom/API_STD_2RD/BurstPressure/APISTD2RDMethods.py",
)

PIPE_CAPACITY = OrderedDict(
    [
        ("asset_integrity/custom/PipeCapacity.py", pc_asset),
        ("structural/pipe_capacity/custom/PipeCapacity.py", pc_custom),
        ("structural/pipe_capacity/common/PipeCapacity.py", pc_common),
    ]
)
FAB_TYPE = {
    "seamless": wt.FabricationType.SEAMLESS,
    "erw": wt.FabricationType.ERW,
    "uoe": wt.FabricationType.UOE,
}


# ---------------------------------------------------------------------------
# Adapters
# ---------------------------------------------------------------------------
def _geom(c, scale=1.0):
    return wt.PipeGeometry(
        c["D"], c["t"], corrosion_allowance=0.0, fabrication_tolerance=0.0
    )


def _mat_pa(c, smys=None, smts=None):
    smys = c["smys"] if smys is None else smys
    smts = max(c["smts"] if smts is None else smts, smys)
    return wt.PipeMaterial(
        "X",
        smys * 1e6,
        smts * 1e6,
        youngs_modulus=c["E"] * 1e6,
        poissons_ratio=c["nu"],
        fabrication_type=FAB_TYPE[c["fab"]],
    )


def _loads(pi=0.0, pe=0.0):
    return wt.DesignLoads(internal_pressure=pi * 1e6, external_pressure=pe * 1e6)


def _pp_mat(smys, smts):
    return pp.PipeMaterial(name="X", SMYS=smys, SMTS=max(smts, smys))


def _cfg(c, code, load_condition, *, pi=0.0, pe=0.0, factors=None, transition=15.0):
    """Minimal PipeCapacity configuration for one pipe, one condition and code."""
    D, t = c["D"], c["t"]
    if factors is None:
        factors = {"Fd": 1.0, "Fp": 1.0, "k": {"API 5L": 0.45}}
    return {
        "basename": "audit",
        "Outer_Pipe": {
            "Geometry": {
                "Nominal_OD": D,
                "Nominal_ID": D - 2 * t,
                "Design_WT": t,
                "Corrosion_Allowance": 0.0,
            },
            "Material": {
                "SMYS": c["smys"],
                "SMUS": c["smts"],
                "Material": "Steel",
                "WeldFactor": {"Seamless": 1.0},
                "E": c["E"],
                "Poissionsratio": c["nu"],
            },
        },
        "Inner_Pipe": None,
        "Material": {"Steel": {"E": c["E"], "Poissionsratio": c["nu"]}},
        "Design": [
            {
                "Load Condition": {"Outer_Pipe": load_condition},
                "InternalPressure": {"Outer_Pipe": pi},
                "ExternalPressure": {"Outer_Pipe": pe},
                "Material": {"temperature_derating": {"Outer_Pipe": {code: 1.0}}},
                "Code": [{"Outer_Pipe": code}],
            }
        ],
        "DesignFactors": {
            code: {load_condition: factors, "D_over_T_Trasition_Ratio": transition}
        },
    }


def _dnv_wall(c, *, gamma_m=1.0, gamma_sc=1.0, pi=0.0, pe=0.0):
    code = "DNV-OS-F101-2013"
    cfg = _cfg(c, code, "internal_pressure", pi=pi, pe=pe)
    section = {"gamma_m": gamma_m, "gamma_sc": gamma_sc, "alpha_fab": c["alpha_fab"]}
    cfg["DesignFactors"][code] = {
        "internal_pressure": dict(section, alpha_u=ALPHA_U),
        "external_pressure": dict(section, ovality=c["f0"]),
        "collapse_propagation": dict(section),
    }
    return pc_custom.DNVWallThickness(cfg, "Outer_Pipe", 0, code)


def _rigid_pipe(c):
    pipe = rp.DNVOSF101Pipe(c["D"], c["t"])
    pipe.Parameters.materialProperties.youngsModulus = c["E"]
    pipe.Parameters.materialProperties.poissionsratio = c["nu"]
    pipe.Parameters.materialFabrication.factors = {"audit": c["alpha_fab"]}
    pipe.minimumYieldStrength = ALPHA_U * c["smys"]
    pipe.minimumTensileStrength = ALPHA_U * c["smts"]
    pipe.ovality = c["f0"]
    return pipe


def _fy(c):
    return ALPHA_U * c["smys"]


def _fu(c):
    return ALPHA_U * c["smts"]


# --- burst ------------------------------------------------------------------
def dnv_pb_ref(c):
    return cc.pressure_containment_resistance(c["D"], c["t"], _fy(c), _fu(c))


def _rigid_burst(c):
    return _rigid_pipe(c)._burstResistance(c["t"], (_fy(c), _fu(c)))


def _wta_containment(c):
    analyzer = wt.WallThicknessAnalyzer(
        _geom(c), _mat_pa(c), _loads(1.0), wt.DesignFactors()
    )
    return analyzer.check_pressure_containment()[1]["p_b"] / 1e6


def _dnv_pb_design(c):
    """Design resistance p_b / (gamma_m gamma_SC), normal class, 2013 factors."""
    return dnv_pb_ref(c) / (1.15 * 1.138)


def _dnv_min_wall_demand(c):
    return 0.6 * _dnv_pb_design(c)


def dnv_min_wall_ref(c):
    p = _dnv_min_wall_demand(c)
    return pp.dnv_wall_thickness(
        p / pp.GAMMA_INC,
        0.0,
        c["D"],
        _pp_mat(c["smys"], c["smts"]),
        "normal",
        t_corr=0.0,
        fab_tol_pct=0.0,
    )


def api1111_pb_ref(c):
    return ppw.api_burst_pressure(c["D"], c["t"], _pp_mat(c["smys"], c["smts"]))


def _pc_burst_1111(path):
    def run(c):
        code = "API RP 1111-2009"
        cfg = _cfg(c, code, "internal_pressure")
        return (
            PIPE_CAPACITY[path]
            .PipeCapacity(cfg)
            .evaluate_burst_pressure_API_RP_1111("Outer_Pipe", code, 0, c["t"])
        )

    return run


def _api1111_demand(c):
    return 0.6 * api1111_pb_ref(c)


def api1111_min_wall_ref(c):
    return br.rp1111_required_wall(
        c["D"], c["smys"] + c["smts"], 15.0, _api1111_demand(c)
    )


def _pc_min_wall_1111(path):
    def run(c):
        code = "API RP 1111-2009"
        cfg = _cfg(c, code, "internal_pressure", pi=_api1111_demand(c))
        return (
            PIPE_CAPACITY[path]
            .PipeCapacity(cfg)
            .evaluate_burst_minimum_thickness_API_RP_1111("Outer_Pipe", code, 0)
        )

    return run


def thick_pb_ref(c):
    return drp.burst_pressure_mpa(c["D"], c["t"], c["smys"], c["smts"])


def _pc_burst_2rd(path):
    def run(c):
        code = "API STD 2RD-2013"
        cfg = _cfg(c, code, "internal_pressure")
        return (
            PIPE_CAPACITY[path]
            .PipeCapacity(cfg)
            .evaluate_burst_pressure_API_STD_2RD("Outer_Pipe", code, 0, c["t"])
        )

    return run


def _thick_demand(c):
    return 0.6 * thick_pb_ref(c)


def _pc_min_wall_2rd(path):
    def run(c):
        code = "API STD 2RD-2013"
        cfg = _cfg(c, code, "internal_pressure", pi=_thick_demand(c))
        return (
            PIPE_CAPACITY[path]
            .PipeCapacity(cfg)
            .evaluate_burst_minimum_thickness_API_STD_2RD("Outer_Pipe", code, 0)
        )

    return run


def _legacy_burst(module):
    def run(c):
        data = {
            "OD": c["D"],
            "ID": c["D"] - 2 * c["t"],
            "S": c["smys"],
            "U": c["smts"],
            "CorrosionAllowance": 0.0,
            "designFactors": {
                "internalPressure": {
                    "hydroStaticTest": 1.0,
                    "design": 1.0,
                    "incidentalPressure": 1.0,
                }
            },
        }
        return module.APISTD2RDBurst(data)["Pb"]

    return run


def barlow_ref(c):
    """Thin-wall Barlow 2 S t / D (transition 0 keeps the thin form)."""
    return br.barlow_burst_pressure(c["D"], c["smys"], 0.0, c["t"], 0.0)


def _strategy_detail(strategy, check, key, pi=1.0, pe=0.0, *, scale=1e-6, mat=None):
    def run(c):
        material = _mat_pa(c) if mat is None else mat(c)
        args = (_geom(c), material, _loads(pi, pe))
        if check in ("_check_pressure_containment",) and isinstance(
            strategy(), (DnvStF101Strategy, DnvStF201Strategy)
        ):
            args = args + (wt.DesignFactors(),)
        return getattr(strategy(), check)(*args)[1][key] * scale

    return run


def _barlow_from(strategy, factor):
    base = _strategy_detail(strategy, "_check_burst", "p_d")
    return lambda c: base(c) / factor


def _iso_containment(c):
    return (
        Iso13623Strategy()._check_pressure_containment(
            _geom(c), _mat_pa(c), _loads(1.0)
        )[1]["p_d"]
        / 1e6
        * 1.39
    )


def _pd_hoop(c):
    details = Pd80102Strategy()._check_hoop_stress(_geom(c), _mat_pa(c), _loads(1.0))[1]
    return 1.0 * details["sigma_allow"] / details["sigma_h"] / 0.72


def _cfr(path):
    def run(c):
        code = "30 CFR Part 250"
        cfg = _cfg(c, code, "internal_pressure", factors={"Fd": 1.0})
        cls = PIPE_CAPACITY[path].CFR_30_Part_250(cfg)
        try:
            return cls.get_burst_pressure("Outer_Pipe", 0, c["t"])
        except TypeError:
            return cls.get_burst_pressure("Outer_Pipe", 0)

    return run


def _other_methods(path, name, key):
    def run(c):
        data = {
            "S": c["smys"],
            "t": c["t"],
            "D": c["D"],
            "F": 1.0,
            "WeldFactor": 1.0,
            "T": 1.0,
            "Pi": 0.0,
            "Po": 0.0,
        }
        return getattr(PIPE_CAPACITY[path].OtherMethodsTobeIncorporated, name)(data)[
            key
        ]

    return run


def _pc_barlow(path, transition):
    def run(c):
        code = "ASME B31.4-2016"
        cfg = _cfg(c, code, "internal_pressure", factors=1.0, transition=transition)
        return (
            PIPE_CAPACITY[path]
            .PipeCapacity(cfg)
            .evaluate_burst_pressure_modified_burlow_equation(
                "Outer_Pipe", code, 0, c["t"]
            )
        )

    return run


def modified_barlow_ref(c):
    return br.barlow_burst_pressure(c["D"], c["smys"], 30.0, c["t"], 0.0)


def _barlow_demand(c):
    return 0.6 * modified_barlow_ref(c)


def modified_barlow_wall_ref(c):
    return br.barlow_required_wall(c["D"], c["smys"], 30.0, _barlow_demand(c))


def _pc_barlow_wall(path):
    def run(c):
        code = "ASME B31.4-2016"
        cfg = _cfg(
            c,
            code,
            "internal_pressure",
            factors=1.0,
            transition=30.0,
            pi=_barlow_demand(c),
        )
        return (
            PIPE_CAPACITY[path]
            .PipeCapacity(cfg)
            .evaluate_burst_minimum_thickness_modified_burlow_equation(
                "Outer_Pipe", code, 0
            )
        )

    return run


# --- collapse ---------------------------------------------------------------
def dnv_pc_ref(c):
    return cc.collapse_pressure(
        c["D"],
        c["t"],
        _fy(c),
        c["E"],
        ovality=c["f0"],
        poisson_ratio=c["nu"],
        alpha_fab=c["alpha_fab"],
    )


def _dnv_terms_pa(c):
    D, t = c["D"], c["t"]
    p_el = 2 * c["E"] * 1e6 * (t / D) ** 3 / (1 - c["nu"] ** 2)
    p_p = _fy(c) * 1e6 * c["alpha_fab"] * 2 * t / D
    return p_el, p_p


def _wta_solver(c):
    p_el, p_p = _dnv_terms_pa(c)
    return (
        wt.WallThicknessAnalyzer._solve_collapse_pressure(
            p_el, p_p, c["f0"], c["D"], c["t"]
        )
        / 1e6
    )


def _f101_characteristic(strategy_cls):
    def run(c):
        return (
            strategy_cls().characteristic_collapse(
                _geom(c), _mat_pa(c), c["t"], f_y=_fy(c) * 1e6
            )["p_c"]
            / 1e6
        )

    return run


def _rigid_collapse(c):
    pipe = _rigid_pipe(c)
    pipe.collapse(c["t"], "audit")
    return pipe.collapsePressure


def api_pc_ref(c):
    return pp.api_collapse_pressure(c["D"], c["t"], c["smys"], E=c["E"], nu=c["nu"])


def _riser_ffs_collapse(c):
    return (
        rjf.collapse_pressure_psi(
            c["D"] * M_TO_IN, c["t"] * M_TO_IN, c["smys"] * MPA_TO_PSI
        )["p_c_psi"]
        / MPA_TO_PSI
    )


def _stress_calc_collapse(c):
    return APISTD2RDCalculations.calculate_collapse_pressure(
        c["D"], c["D"] - 2 * c["t"], c["t"], c["smys"], c["E"], c["nu"], c["alpha_fab"]
    )["combined_collapse"]


def _legacy_collapse(c):
    data = {
        "S": c["smys"],
        "t": c["t"],
        "ID": c["D"] - 2 * c["t"],
        "OD": c["D"],
        "E": c["E"],
        "Poissionsratio": c["nu"],
        "alphafab": c["alpha_fab"],
    }
    return legacy_2rd.APISTD2RDCollapse(data)["Pc"]


def _pc_collapse_2rd(path):
    def run(c):
        code = "API STD 2RD-2013"
        cfg = _cfg(c, code, "external_pressure")
        return (
            PIPE_CAPACITY[path]
            .PipeCapacity(cfg)
            .evaluate_collapse_pressure_API_STD_2RD("Outer_Pipe", code, 0, c["t"])
        )

    return run


def _api_strategy_pc(strategy, check):
    def run(c):
        s = strategy()
        if check == "_collapse_pressures":
            return s._collapse_pressures(_geom(c), _mat_pa(c))[2] / 1e6
        return getattr(s, check)(_geom(c), _mat_pa(c), _loads())[1]["p_c"] / 1e6

    return run


def tr5c3_ref(c):
    return casing.collapse_pressure(
        c["D"] * M_TO_IN, c["t"] * M_TO_IN, c["smys"] * MPA_TO_PSI
    )[0]


def _tr5c3(path):
    def run(c):
        cfg = _cfg(c, "API TR 5C3-2018", "external_pressure")
        geometry = cfg["Outer_Pipe"]["Geometry"]
        for key in ("Nominal_OD", "Nominal_ID", "Design_WT"):
            geometry[key] *= M_TO_IN
        cfg["Outer_Pipe"]["Material"]["SMYS"] = c["smys"] * MPA_TO_PSI
        member = PIPE_CAPACITY[path].API_TR_5C3(cfg, "Outer_Pipe", 0)
        return member.get_collapse_pressure(c["t"] * M_TO_IN)

    return run


# --- propagation ------------------------------------------------------------
def dnv_ppr_ref(c):
    return cc.propagation_pressure(c["D"], c["t"], _fy(c), c["alpha_fab"])


def _rigid_propagation(c):
    pipe = _rigid_pipe(c)
    pipe.Parameters.loadPressure.external = 0.0
    pipe.Parameters.loadPressure.minimumInternal = 0.0
    pipe.propagationBuckling(c["t"], "audit")
    return pipe.propagationPressure  # None outside 15 < D/t < 45


def api_ppr_ref(c):
    return pp.api_propagating_buckle_pressure(c["D"], c["t"], c["smys"])


def _pc_propagation(path):
    def run(c):
        code = "API RP 1111-2009"
        cfg = _cfg(c, code, "collapse_propagation")
        return (
            PIPE_CAPACITY[path]
            .PipeCapacity(cfg)
            .evaluate_collapse_propagation_pressure_API_RP_1111(
                "Outer_Pipe", code, 0, c["t"]
            )
        )

    return run


def _propagation_demand(c):
    return 0.5 * 0.8 * api_ppr_ref(c)


def _pc_propagation_wall(path):
    def run(c):
        code = "API RP 1111-2009"
        cfg = _cfg(
            c,
            code,
            "collapse_propagation",
            pe=_propagation_demand(c),
            factors={"Fp": 0.8},
        )
        return (
            PIPE_CAPACITY[path]
            .PipeCapacity(cfg)
            .evaluate_collapse_propagation_minimum_thickness_API_RP_1111(
                "Outer_Pipe", code, 0
            )
        )

    return run


def api_ppr_wall_ref(c):
    """Closed-form inverse of 0.80 x 24 SMYS (t/D)^2.4 = demand."""
    return c["D"] * (_propagation_demand(c) / 0.8 / 24.0 / c["smys"]) ** (1 / 2.4)


AI, CU, CO = PIPE_CAPACITY.keys()

# (group, formula, quantity, {member: callable}); the first member is the reference.
FORMULAS = [
    (
        "burst",
        "DNV-OS-F101 (2013) pressure containment p_b = 2t/(D-t) 2/sqrt3 min(fy, fu/1.15)",
        "pressure",
        OrderedDict(
            [
                (
                    "code_checks/dnv_os_f101.py:pressure_containment_resistance",
                    dnv_pb_ref,
                ),
                (
                    "subsea/pipeline/pipeline_pressure.py:dnv_burst_resistance",
                    lambda c: pp.dnv_burst_resistance(
                        c["D"], c["t"], _pp_mat(c["smys"], c["smts"])
                    ),
                ),
                (
                    "structural/analysis/wall_thickness.py:WallThicknessAnalyzer.check_pressure_containment",
                    _wta_containment,
                ),
                (
                    "structural/analysis/wall_thickness_codes/dnv_st_f101.py:DnvStF101Strategy._check_pressure_containment",
                    _strategy_detail(
                        DnvStF101Strategy, "_check_pressure_containment", "p_b"
                    ),
                ),
                (
                    "structural/analysis/wall_thickness_codes/dnv_st_f201.py:DnvStF201Strategy._check_pressure_containment",
                    _strategy_detail(
                        DnvStF201Strategy, "_check_pressure_containment", "p_b"
                    ),
                ),
                (
                    "structural/pipe_capacity/custom/DNV_OS_F201/dnv_os_f201_lrfd_wsd.py:bursting_resistance",
                    lambda c: f201.bursting_resistance(c["D"], c["t"], _fy(c), _fu(c)),
                ),
                (
                    "structural/pipe_capacity/custom/DNV_OS_F101/RigidPipe.py:DNVOSF101Pipe._burstResistance",
                    _rigid_burst,
                ),
                (
                    "structural/pipe_capacity/custom/PipeCapacity.py:DNVWallThickness._pressure_containment_allowable",
                    lambda c: _dnv_wall(c)._pressure_containment_allowable(c["t"]),
                ),
            ]
        ),
    ),
    (
        "burst",
        "DNV-OS-F101 (2013) burst minimum wall, normal class (gamma_m 1.15, gamma_SC 1.138)",
        "wall",
        OrderedDict(
            [
                (
                    "subsea/pipeline/pipeline_pressure.py:dnv_wall_thickness",
                    dnv_min_wall_ref,
                ),
                (
                    "structural/pipe_capacity/custom/PipeCapacity.py:DNVWallThickness.get_burst_minimum_thickness",
                    lambda c: _dnv_wall(
                        c, gamma_m=1.15, gamma_sc=1.138, pi=_dnv_min_wall_demand(c)
                    ).get_burst_minimum_thickness(),
                ),
            ]
        ),
    ),
    (
        "burst",
        "API RP 1111 (2009) Eq. 4/5 burst, D/t <= 15 0.45(S+U)ln(D/Di), else 0.90(S+U)t/(D-t)",
        "pressure",
        OrderedDict(
            [
                (
                    "subsea/pipeline/pipeline_pressure_workflow.py:api_burst_pressure",
                    api1111_pb_ref,
                ),
                (
                    "subsea/pipeline/pipeline_pressure.py:api_combined_loading_internal_check[p_b]",
                    lambda c: pp.api_combined_loading_internal_check(
                        0.0,
                        0.0,
                        0.0,
                        0.0,
                        c["D"],
                        c["t"],
                        _pp_mat(c["smys"], c["smts"]),
                    )["p_b"],
                ),
                (
                    "structural/analysis/wall_thickness_codes/api_rp_1111.py:ApiRp1111Strategy._check_burst",
                    _strategy_detail(ApiRp1111Strategy, "_check_burst", "p_b"),
                ),
                (
                    "structural/pipe_capacity/burst_regime.py:rp1111_burst_pressure",
                    lambda c: br.rp1111_burst_pressure(
                        c["D"], c["smys"] + c["smts"], 15.0, c["t"]
                    ),
                ),
                (
                    f"{AI}:PipeCapacity.evaluate_burst_pressure_API_RP_1111",
                    _pc_burst_1111(AI),
                ),
                (
                    f"{CU}:PipeCapacity.evaluate_burst_pressure_API_RP_1111",
                    _pc_burst_1111(CU),
                ),
                (
                    f"{CO}:PipeCapacity.evaluate_burst_pressure_API_RP_1111",
                    _pc_burst_1111(CO),
                ),
            ]
        ),
    ),
    (
        "burst",
        "API RP 1111 (2009) burst minimum wall in the regime of the wall",
        "wall",
        OrderedDict(
            [
                (
                    "structural/pipe_capacity/burst_regime.py:rp1111_required_wall",
                    api1111_min_wall_ref,
                ),
                (
                    f"{AI}:PipeCapacity.evaluate_burst_minimum_thickness_API_RP_1111",
                    _pc_min_wall_1111(AI),
                ),
                (
                    f"{CU}:PipeCapacity.evaluate_burst_minimum_thickness_API_RP_1111",
                    _pc_min_wall_1111(CU),
                ),
                (
                    f"{CO}:PipeCapacity.evaluate_burst_minimum_thickness_API_RP_1111",
                    _pc_min_wall_1111(CO),
                ),
            ]
        ),
    ),
    (
        "burst",
        "API STD 2RD (2013) thick-wall burst p_b = 0.45(S+U)ln(D/(D-2t))",
        "pressure",
        OrderedDict(
            [
                (
                    "drilling_riser/postprocess/pressure.py:burst_pressure_mpa",
                    thick_pb_ref,
                ),
                (
                    "structural/analysis/wall_thickness_codes/api_std_2rd.py:ApiStd2rdStrategy._check_burst",
                    _strategy_detail(ApiStd2rdStrategy, "_check_burst", "p_b"),
                ),
                (
                    "structural/analysis/wall_thickness_codes/api_std_2rd.py:ApiStd2rdStrategy._check_combined[p_b]",
                    lambda c: (
                        ApiStd2rdStrategy()._check_combined(
                            _geom(c), _mat_pa(c), _loads()
                        )[1]["p_b"]
                        / 1e6
                    ),
                ),
                (
                    "structural/analysis/wall_thickness_codes/api_rp_2rd.py:ApiRp2rdStrategy._check_burst",
                    _strategy_detail(ApiRp2rdStrategy, "_check_burst", "p_b"),
                ),
                (
                    "subsea/pipeline/calculations/stress_calculations.py:APISTD2RDCalculations.calculate_burst_pressure",
                    lambda c: APISTD2RDCalculations.calculate_burst_pressure(
                        c["D"], c["D"] - 2 * c["t"], c["smys"], c["smts"], 0.0
                    ),
                ),
                (
                    "structural/pipe_capacity/custom/API_STD_2RD/APISTD2RDMethods.py:APISTD2RDBurst",
                    _legacy_burst(legacy_2rd),
                ),
                (
                    "structural/pipe_capacity/custom/API_STD_2RD/BurstPressure/APISTD2RDMethods.py:APISTD2RDBurst",
                    _legacy_burst(legacy_2rd_burst),
                ),
                (
                    f"{AI}:PipeCapacity.evaluate_burst_pressure_API_STD_2RD",
                    _pc_burst_2rd(AI),
                ),
                (
                    f"{CU}:PipeCapacity.evaluate_burst_pressure_API_STD_2RD",
                    _pc_burst_2rd(CU),
                ),
                (
                    f"{CO}:PipeCapacity.evaluate_burst_pressure_API_STD_2RD",
                    _pc_burst_2rd(CO),
                ),
            ]
        ),
    ),
    (
        "burst",
        "API STD 2RD (2013) thick-wall burst minimum wall",
        "wall",
        OrderedDict(
            [
                (
                    f"{CU}:PipeCapacity.evaluate_burst_minimum_thickness_API_STD_2RD",
                    _pc_min_wall_2rd(CU),
                ),
                (
                    f"{AI}:PipeCapacity.evaluate_burst_minimum_thickness_API_STD_2RD",
                    _pc_min_wall_2rd(AI),
                ),
                (
                    f"{CO}:PipeCapacity.evaluate_burst_minimum_thickness_API_STD_2RD",
                    _pc_min_wall_2rd(CO),
                ),
            ]
        ),
    ),
    (
        "burst",
        "Barlow thin wall 2 S t / D (design factors divided out)",
        "pressure",
        OrderedDict(
            [
                (
                    "structural/pipe_capacity/burst_regime.py:barlow_burst_pressure(transition=0)",
                    barlow_ref,
                ),
                (
                    "structural/analysis/wall_thickness_codes/asme_b31_4.py:AsmeB314Strategy._check_burst / 0.72",
                    _barlow_from(AsmeB314Strategy, 0.72),
                ),
                (
                    "structural/analysis/wall_thickness_codes/asme_b31_8.py:AsmeB318Strategy._check_burst / 0.72",
                    _barlow_from(AsmeB318Strategy, 0.72),
                ),
                (
                    "structural/analysis/wall_thickness_codes/iso_13623.py:Iso13623Strategy._check_pressure_containment x 1.39",
                    _iso_containment,
                ),
                (
                    "structural/analysis/wall_thickness_codes/pd_8010_2.py:Pd80102Strategy._check_hoop_stress / 0.72",
                    _pd_hoop,
                ),
                (f"{AI}:CFR_30_Part_250.get_burst_pressure", _cfr(AI)),
                (f"{CU}:CFR_30_Part_250.get_burst_pressure", _cfr(CU)),
                (f"{CO}:CFR_30_Part_250.get_burst_pressure", _cfr(CO)),
                *[
                    (
                        f"{path}:OtherMethodsTobeIncorporated.{name}",
                        _other_methods(path, name, "MaximumDesignPressure"),
                    )
                    for path in (AI,)
                    for name in ("ASMEB314InternalPressure", "ASMEB318InternalPressure")
                ],
            ]
        ),
    ),
    (
        "burst",
        "Modified Barlow, 2St/D at D/t >= 30, 2St/(D-t) below",
        "pressure",
        OrderedDict(
            [
                (
                    "structural/pipe_capacity/burst_regime.py:barlow_burst_pressure(transition=30)",
                    modified_barlow_ref,
                ),
                (
                    f"{AI}:PipeCapacity.evaluate_burst_pressure_modified_burlow_equation",
                    _pc_barlow(AI, 30.0),
                ),
                (
                    f"{CU}:PipeCapacity.evaluate_burst_pressure_modified_burlow_equation",
                    _pc_barlow(CU, 30.0),
                ),
                (
                    f"{CO}:PipeCapacity.evaluate_burst_pressure_modified_burlow_equation",
                    _pc_barlow(CO, 30.0),
                ),
                *[
                    (
                        f"{path}:OtherMethodsTobeIncorporated.{name}",
                        _other_methods(path, name, "MaximumDesignPressure"),
                    )
                    for path in (CU, CO)
                    for name in ("ASMEB314InternalPressure", "ASMEB318InternalPressure")
                ],
            ]
        ),
    ),
    (
        "burst",
        "Modified Barlow minimum wall (transition 30)",
        "wall",
        OrderedDict(
            [
                (
                    "structural/pipe_capacity/burst_regime.py:barlow_required_wall",
                    modified_barlow_wall_ref,
                ),
                (
                    f"{AI}:PipeCapacity.evaluate_burst_minimum_thickness_modified_burlow_equation",
                    _pc_barlow_wall(AI),
                ),
                (
                    f"{CU}:PipeCapacity.evaluate_burst_minimum_thickness_modified_burlow_equation",
                    _pc_barlow_wall(CU),
                ),
                (
                    f"{CO}:PipeCapacity.evaluate_burst_minimum_thickness_modified_burlow_equation",
                    _pc_barlow_wall(CO),
                ),
            ]
        ),
    ),
    (
        "collapse",
        "DNV-OS-F101 (2013) collapse cubic (pc-pel)(pc^2-pp^2) = pc pel pp f0 D/t",
        "pressure",
        OrderedDict(
            [
                ("code_checks/dnv_os_f101.py:collapse_pressure", dnv_pc_ref),
                (
                    "subsea/pipeline/pipeline_pressure_dnv.py:dnv_collapse_pressure (SMYS := SMYS alpha_fab)",
                    lambda c: ppd.dnv_collapse_pressure(
                        c["D"],
                        c["t"],
                        _pp_mat(c["smys"] * c["alpha_fab"], c["smts"]),
                        f_0=c["f0"],
                        E=c["E"],
                        nu=c["nu"],
                    ),
                ),
                (
                    "structural/analysis/wall_thickness_codes/dnv_st_f101.py:DnvStF101Strategy.characteristic_collapse",
                    _f101_characteristic(DnvStF101Strategy),
                ),
                (
                    "structural/analysis/wall_thickness_codes/dnv_st_f201.py:_F201CollapseStrategy.characteristic_collapse",
                    _f101_characteristic(_F201CollapseStrategy),
                ),
                (
                    "structural/analysis/wall_thickness.py:WallThicknessAnalyzer._solve_collapse_pressure",
                    _wta_solver,
                ),
                (
                    "structural/analysis/wall_thickness_codes/iso_13623.py:Iso13623Strategy._check_collapse (sigma_y := fy)",
                    _strategy_detail(
                        Iso13623Strategy,
                        "_check_collapse",
                        "p_c",
                        0.0,
                        1.0,
                        mat=lambda c: _mat_pa(c, smys=_fy(c)),
                    ),
                ),
                (
                    "structural/analysis/wall_thickness_codes/pd_8010_2.py:Pd80102Strategy._check_collapse (sigma_y := fy alpha_fab)",
                    _strategy_detail(
                        Pd80102Strategy,
                        "_check_collapse",
                        "p_c",
                        0.0,
                        1.0,
                        mat=lambda c: _mat_pa(c, smys=_fy(c) * c["alpha_fab"]),
                    ),
                ),
                (
                    "structural/pipe_capacity/custom/PipeCapacity.py:DNVWallThickness._collapse_pressure",
                    lambda c: _dnv_wall(c)._collapse_pressure(c["t"]),
                ),
                (
                    "structural/pipe_capacity/custom/DNV_OS_F101/RigidPipe.py:DNVOSF101Pipe.collapse",
                    _rigid_collapse,
                ),
            ]
        ),
    ),
    (
        "collapse",
        "API RP 1111 (2009) Eq. 10-12 / API STD 2RD collapse pc = py pel / sqrt(py^2 + pel^2)",
        "pressure",
        OrderedDict(
            [
                (
                    "subsea/pipeline/pipeline_pressure.py:api_collapse_pressure",
                    api_pc_ref,
                ),
                (
                    "structural/analysis/wall_thickness_codes/api_rp_1111.py:ApiRp1111Strategy._check_collapse",
                    _api_strategy_pc(ApiRp1111Strategy, "_check_collapse"),
                ),
                (
                    "structural/analysis/wall_thickness_codes/api_rp_2rd.py:ApiRp2rdStrategy._check_collapse",
                    _api_strategy_pc(ApiRp2rdStrategy, "_check_collapse"),
                ),
                (
                    "structural/analysis/wall_thickness_codes/api_std_2rd.py:ApiStd2rdStrategy._collapse_pressures",
                    _api_strategy_pc(ApiStd2rdStrategy, "_collapse_pressures"),
                ),
                (
                    "structural/analysis/wall_thickness_codes/asme_b31_4.py:AsmeB314Strategy._check_collapse",
                    _api_strategy_pc(AsmeB314Strategy, "_check_collapse"),
                ),
                (
                    "structural/analysis/wall_thickness_codes/asme_b31_8.py:AsmeB318Strategy._check_collapse",
                    _api_strategy_pc(AsmeB318Strategy, "_check_collapse"),
                ),
                (
                    "asset_integrity/riser_joint_ffs.py:collapse_pressure_psi",
                    _riser_ffs_collapse,
                ),
                (
                    "drilling_riser/postprocess/pressure.py:collapse_pressure_mpa",
                    lambda c: drp.collapse_pressure_mpa(
                        c["D"], c["t"], c["smys"], e=c["E"], nu=c["nu"]
                    ),
                ),
                (
                    "subsea/pipeline/calculations/stress_calculations.py:APISTD2RDCalculations.calculate_collapse_pressure",
                    _stress_calc_collapse,
                ),
                (
                    "structural/pipe_capacity/custom/API_STD_2RD/APISTD2RDMethods.py:APISTD2RDCollapse",
                    _legacy_collapse,
                ),
                (
                    f"{AI}:PipeCapacity.evaluate_collapse_pressure_API_STD_2RD",
                    _pc_collapse_2rd(AI),
                ),
                (
                    f"{CU}:PipeCapacity.evaluate_collapse_pressure_API_STD_2RD",
                    _pc_collapse_2rd(CU),
                ),
                (
                    f"{CO}:PipeCapacity.evaluate_collapse_pressure_API_STD_2RD",
                    _pc_collapse_2rd(CO),
                ),
            ]
        ),
    ),
    (
        "collapse",
        "API TR 5C3 (2008) collapse by regime [psi]",
        "pressure",
        OrderedDict(
            [
                ("well/tubulars/casing.py:collapse_pressure", tr5c3_ref),
                (f"{AI}:API_TR_5C3.get_collapse_pressure", _tr5c3(AI)),
                (f"{CU}:API_TR_5C3.get_collapse_pressure", _tr5c3(CU)),
                (f"{CO}:API_TR_5C3.get_collapse_pressure", _tr5c3(CO)),
            ]
        ),
    ),
    (
        "propagation",
        "DNV-OS-F101 (2013) Eq. 5.16 p_pr = 35 fy alpha_fab (t/D)^2.5",
        "pressure",
        OrderedDict(
            [
                ("code_checks/dnv_os_f101.py:propagation_pressure", dnv_ppr_ref),
                (
                    "subsea/pipeline/pipeline_pressure_dnv.py:dnv_propagating_buckle_pressure (SMYS := SMYS alpha_fab)",
                    lambda c: ppd.dnv_propagating_buckle_pressure(
                        c["D"], c["t"], _pp_mat(c["smys"] * c["alpha_fab"], c["smts"])
                    ),
                ),
                (
                    "structural/analysis/wall_thickness_codes/dnv_st_f101.py:DnvStF101Strategy._check_propagation_buckling",
                    lambda c: (
                        DnvStF101Strategy()._check_propagation_buckling(
                            _geom(c), _mat_pa(c), _loads(), wt.DesignFactors()
                        )[1]["p_pr"]
                        / 1e6
                    ),
                ),
                (
                    "structural/pipe_capacity/custom/PipeCapacity.py:DNVWallThickness.get_propagation_pressure",
                    lambda c: _dnv_wall(c).get_propagation_pressure(c["t"]),
                ),
                (
                    "structural/pipe_capacity/custom/DNV_OS_F101/RigidPipe.py:DNVOSF101Pipe.propagationBuckling",
                    _rigid_propagation,
                ),
            ]
        ),
    ),
    (
        "propagation",
        "p_pr = 24 S (t/D)^2.4 (API RP 1111 (2009) Eq. 18; ASME B31.4/B31.8, ISO 13623, PD 8010-2 strategies)",
        "pressure",
        OrderedDict(
            [
                (
                    "subsea/pipeline/pipeline_pressure.py:api_propagating_buckle_pressure",
                    api_ppr_ref,
                ),
                (
                    "structural/analysis/wall_thickness_codes/api_rp_1111.py:ApiRp1111Strategy._check_propagation",
                    _strategy_detail(
                        ApiRp1111Strategy, "_check_propagation", "p_pr", 0.0, 1.0
                    ),
                ),
                (
                    "structural/analysis/wall_thickness_codes/asme_b31_4.py:AsmeB314Strategy._check_propagation",
                    _strategy_detail(
                        AsmeB314Strategy, "_check_propagation", "p_pr", 0.0, 1.0
                    ),
                ),
                (
                    "structural/analysis/wall_thickness_codes/asme_b31_8.py:AsmeB318Strategy._check_propagation",
                    _strategy_detail(
                        AsmeB318Strategy, "_check_propagation", "p_pr", 0.0, 1.0
                    ),
                ),
                (
                    "structural/analysis/wall_thickness_codes/iso_13623.py:Iso13623Strategy._check_propagation",
                    _strategy_detail(
                        Iso13623Strategy, "_check_propagation", "p_pr", 0.0, 1.0
                    ),
                ),
                (
                    "structural/analysis/wall_thickness_codes/pd_8010_2.py:Pd80102Strategy._check_propagation",
                    _strategy_detail(
                        Pd80102Strategy, "_check_propagation", "p_pr", 0.0, 1.0
                    ),
                ),
                (
                    f"{AI}:PipeCapacity.evaluate_collapse_propagation_pressure_API_RP_1111",
                    _pc_propagation(AI),
                ),
                (
                    f"{CU}:PipeCapacity.evaluate_collapse_propagation_pressure_API_RP_1111",
                    _pc_propagation(CU),
                ),
                (
                    f"{CO}:PipeCapacity.evaluate_collapse_propagation_pressure_API_RP_1111",
                    _pc_propagation(CO),
                ),
            ]
        ),
    ),
    (
        "propagation",
        "API RP 1111 (2009) propagation minimum wall, f_p = 0.80, plain external pressure",
        "wall",
        OrderedDict(
            [
                ("closed form D (p / (0.80 x 24 S))^(1/2.4)", api_ppr_wall_ref),
                (
                    f"{AI}:PipeCapacity.evaluate_collapse_propagation_minimum_thickness_API_RP_1111",
                    _pc_propagation_wall(AI),
                ),
                (
                    f"{CU}:PipeCapacity.evaluate_collapse_propagation_minimum_thickness_API_RP_1111",
                    _pc_propagation_wall(CU),
                ),
                (
                    f"{CO}:PipeCapacity.evaluate_collapse_propagation_minimum_thickness_API_RP_1111",
                    _pc_propagation_wall(CO),
                ),
            ]
        ),
    ),
]


#: Members of different standards: compared only to report the ratio.
CROSS_STANDARD = [
    (
        "burst",
        "API RP 1111 two-range / API STD 2RD thick-wall",
        api1111_pb_ref,
        thick_pb_ref,
    ),
    (
        "burst",
        "Barlow thin wall / modified Barlow (transition 30)",
        barlow_ref,
        modified_barlow_ref,
    ),
    (
        "collapse",
        "API RP 1111 shell form / DNV-OS-F101 cubic (fy = 0.96 SMYS)",
        api_pc_ref,
        dnv_pc_ref,
    ),
    (
        "propagation",
        "API RP 1111 24 S (t/D)^2.4 / DNV-OS-F101 35 fy afab (t/D)^2.5",
        api_ppr_ref,
        dnv_ppr_ref,
    ),
]


def _evaluate(func, case):
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            value = func(case)
    except Exception as exc:  # recorded, not hidden: the CSV keeps the failure
        return None, f"error: {type(exc).__name__}: {exc}".replace("\n", " ")[:160]
    if value is None:
        return None, "not evaluated (member returns None)"
    return float(value), ""


def run(cases=None):
    cases = make_cases() if cases is None else cases
    rows, summary = [], []
    for group, formula, quantity, members in FORMULAS:
        names = list(members)
        reference = names[0]
        ref_values = [_evaluate(members[reference], c) for c in cases]
        for name in names:
            worst = (0.0, None, 0.0)
            errors = 0
            for case, (ref_value, _) in zip(cases, ref_values):
                value, note = (
                    _evaluate(members[name], case)
                    if name != reference
                    else (ref_value, "")
                )
                rel = ""
                if value is None or ref_value is None:
                    errors += 1
                elif ref_value is not None and ref_value != 0.0:
                    rel_value = (value - ref_value) / abs(ref_value)
                    rel = f"{rel_value:.3e}"
                    if abs(rel_value) > abs(worst[0]):
                        worst = (rel_value, case["case"], value)
                rows.append(
                    {
                        "group": group,
                        "formula": formula,
                        "member": name,
                        "case": case["case"],
                        "value": note if value is None else repr(value),
                        "reference_member": reference,
                        "rel_diff": rel,
                    }
                )
            if name != reference:
                summary.append(
                    (group, formula, quantity, name, reference, worst, errors)
                )
    return rows, summary


def main() -> None:
    rows, summary = run()
    OUT.parent.mkdir(parents=True, exist_ok=True)
    with OUT.open("w", newline="") as handle:
        writer = csv.DictWriter(
            handle,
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
        writer.writerows(rows)
    print(f"wrote {len(rows)} rows to {OUT.relative_to(REPO)}")
    current = None
    for group, formula, quantity, name, reference, worst, errors in summary:
        if formula != current:
            print(f"\n[{group}] {formula}\n  reference: {reference}")
            current = formula
        rel, case, _ = worst
        side = ""
        if abs(rel) > 1e-9:
            higher = rel > 0
            unsafe_member = (
                name if (higher == (quantity == "pressure")) else "reference"
            )
            side = (
                f"  unsafe side: {'member' if unsafe_member == name else 'reference'}"
            )
        note = f"  ({errors} cases not evaluated)" if errors else ""
        print(
            f"  max |rel diff| {abs(rel):.3e} (signed {rel:+.3e}, case {case}){side}{note}\n"
            f"    {name}"
        )
    print("\nDifferent standards (ratio first / second, not a defect):")
    cases = make_cases()
    for group, label, first, second in CROSS_STANDARD:
        ratios = [(first(c) / second(c), c["case"]) for c in cases]
        low, high = min(ratios), max(ratios)
        print(
            f"  [{group}] {label}: min {low[0]:.4f} (case {low[1]}), "
            f"max {high[0]:.4f} (case {high[1]})"
        )


if __name__ == "__main__":
    main()
    from _split import split_by_group

    split_by_group(OUT)
