"""Every implementation of burst, collapse and propagation pressure agrees with
the others of the same formula (duplicate-engine audit, 2026-12-20).

One test per group runs all members on the same 50 deterministic cases, adapted
to one SI signature (m, MPa). Members of one formula must agree to 1e-9
relative. Members of another standard are compared by their documented ratio
or by the standard they state. The audit script
``scripts/audits/duplicate_engines/pipe_pressure.py`` writes the full table.
"""

from __future__ import annotations

import importlib
import inspect
import math
import random

import pytest

from digitalmodel.asset_integrity import riser_joint_ffs as rjf
from digitalmodel.asset_integrity.custom import PipeCapacity as pc_asset
from digitalmodel.code_checks import dnv_os_f101 as cc
from digitalmodel.drilling_riser.postprocess import pressure as drp
from digitalmodel.structural.analysis import wall_thickness as wt
from digitalmodel.structural.analysis.wall_thickness_codes.api_rp_1111 import (
    ApiRp1111Strategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.api_rp_2rd import (
    ApiRp2rdStrategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.api_std_2rd import (
    ApiStd2rdStrategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.asme_b31_4 import (
    AsmeB314Strategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.asme_b31_8 import (
    AsmeB318Strategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import (
    DnvStF101Strategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f201 import (
    DnvStF201Strategy,
    _F201CollapseStrategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.iso_13623 import (
    Iso13623Strategy,
)
from digitalmodel.structural.analysis.wall_thickness_codes.pd_8010_2 import (
    Pd80102Strategy,
)
from digitalmodel.structural.pipe_capacity import burst_regime as br
from digitalmodel.structural.pipe_capacity.common import PipeCapacity as pc_common
from digitalmodel.structural.pipe_capacity.custom import PipeCapacity as pc_custom
from digitalmodel.structural.pipe_capacity.custom.API_STD_2RD import (
    APISTD2RDMethods as legacy,
)
from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101 import RigidPipe as rp
from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F201 import (
    dnv_os_f201_lrfd_wsd as f201,
)
from digitalmodel.subsea.pipeline import pipeline_pressure as pp
from digitalmodel.subsea.pipeline import pipeline_pressure_dnv as ppd
from digitalmodel.subsea.pipeline import pipeline_pressure_workflow as ppw
from digitalmodel.subsea.pipeline.calculations.stress_calculations import (
    APISTD2RDCalculations,
)

# The package re-exports a ``casing`` function; take the module itself.
casing = importlib.import_module("digitalmodel.well.tubulars.casing")

REL = 1e-9
ALPHA_U = 0.96  # DNV-OS-F101 (2013) Table 5-4, normal supply
E_MPA = 30.0e6 * 6.894757293168361e-3  # 30e6 psi, riser_joint_ffs' fixed modulus
MPA_TO_PSI = 1.0 / 6.894757293168361e-3
M_TO_IN = 1.0 / 0.0254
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
]  # API 5L SMYS, SMTS [MPa]
FABRICATION = [("seamless", 1.00), ("erw", 0.93), ("uoe", 0.85)]
FAB_TYPE = {
    "seamless": wt.FabricationType.SEAMLESS,
    "erw": wt.FabricationType.ERW,
    "uoe": wt.FabricationType.UOE,
}
COPIES = {"asset_integrity": pc_asset, "custom": pc_custom, "common": pc_common}


def _cases():
    """50 cases: D/t 10 to 50, SMYS 245 to 555 MPa, three fabrication routes."""
    rng = random.Random(20261220)
    cases = []
    for i in range(50):
        d_over_t = 10.0 + 40.0 * i / 49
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
                "nu": 0.3,
                "f0": 0.005,
            }
        )
    return cases


CASES = _cases()


def _assert_agree(reference, members, cases=CASES, rel=REL):
    failures = []
    for case in cases:
        expected = reference(case)
        for name, member in members.items():
            value = member(case)
            if not math.isclose(value, expected, rel_tol=rel, abs_tol=0.0):
                failures.append((name, case["case"], value, expected))
    assert not failures, failures[:5]


def _geom(c):
    return wt.PipeGeometry(
        c["D"], c["t"], corrosion_allowance=0.0, fabrication_tolerance=0.0
    )


def _mat(c, smys=None):
    smys = c["smys"] if smys is None else smys
    return wt.PipeMaterial(
        "X",
        smys * 1e6,
        max(c["smts"], smys) * 1e6,
        youngs_modulus=c["E"] * 1e6,
        poissons_ratio=c["nu"],
        fabrication_type=FAB_TYPE[c["fab"]],
    )


def _loads(pi=0.0, pe=0.0):
    return wt.DesignLoads(internal_pressure=pi * 1e6, external_pressure=pe * 1e6)


def _pp_mat(smys, smts):
    return pp.PipeMaterial(name="X", SMYS=smys, SMTS=max(smts, smys))


def _cfg(c, code, condition, *, pi=0.0, pe=0.0, factors=None, transition=15.0):
    if factors is None:
        factors = {"Fd": 1.0, "Fp": 1.0, "k": {"API 5L": 0.45}}
    return {
        "basename": "test",
        "Outer_Pipe": {
            "Geometry": {
                "Nominal_OD": c["D"],
                "Nominal_ID": c["D"] - 2 * c["t"],
                "Design_WT": c["t"],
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
                "Load Condition": {"Outer_Pipe": condition},
                "InternalPressure": {"Outer_Pipe": pi},
                "ExternalPressure": {"Outer_Pipe": pe},
                "Material": {"temperature_derating": {"Outer_Pipe": {code: 1.0}}},
                "Code": [{"Outer_Pipe": code}],
            }
        ],
        "DesignFactors": {
            code: {condition: factors, "D_over_T_Trasition_Ratio": transition}
        },
    }


def _dnv_wall(c, gamma_m=1.0, gamma_sc=1.0, pi=0.0):
    code = "DNV-OS-F101-2013"
    cfg = _cfg(c, code, "internal_pressure", pi=pi)
    section = {"gamma_m": gamma_m, "gamma_sc": gamma_sc, "alpha_fab": c["alpha_fab"]}
    cfg["DesignFactors"][code] = {
        "internal_pressure": dict(section, alpha_u=ALPHA_U),
        "external_pressure": dict(section, ovality=c["f0"]),
        "collapse_propagation": dict(section),
    }
    return pc_custom.DNVWallThickness(cfg, "Outer_Pipe", 0, code)


def _rigid(c):
    pipe = rp.DNVOSF101Pipe(c["D"], c["t"])
    pipe.Parameters.materialProperties.youngsModulus = c["E"]
    pipe.Parameters.materialProperties.poissionsratio = c["nu"]
    pipe.Parameters.materialFabrication.factors = {"test": c["alpha_fab"]}
    pipe.Parameters.loadPressure.external = 0.0
    pipe.Parameters.loadPressure.minimumInternal = 0.0
    pipe.minimumYieldStrength = ALPHA_U * c["smys"]
    pipe.minimumTensileStrength = ALPHA_U * c["smts"]
    pipe.ovality = c["f0"]
    return pipe


def _fy(c):
    return ALPHA_U * c["smys"]


def _copy_method(copy, method, code, condition, *, with_wall=True, **cfg):
    def run(c):
        kwargs = {k: (v(c) if callable(v) else v) for k, v in cfg.items()}
        capacity = COPIES[copy].PipeCapacity(_cfg(c, code, condition, **kwargs))
        args = ("Outer_Pipe", code, 0, c["t"]) if with_wall else ("Outer_Pipe", code, 0)
        return getattr(capacity, method)(*args)

    return run


# ---------------------------------------------------------------------------
# Burst and burst minimum wall
# ---------------------------------------------------------------------------
def test_burst_members_agree():
    # DNV-OS-F101 (2013) pressure containment p_b = 2t/(D-t) 2/sqrt3 min(fy, fu/1.15).
    def dnv_pb(c):
        return cc.pressure_containment_resistance(
            c["D"], c["t"], _fy(c), ALPHA_U * c["smts"]
        )

    def strategy_pb(strategy):
        return lambda c: (
            strategy()._check_pressure_containment(
                _geom(c), _mat(c), _loads(1.0), wt.DesignFactors()
            )[1]["p_b"]
            / 1e6
        )

    _assert_agree(
        dnv_pb,
        {
            "pipeline_pressure.dnv_burst_resistance": lambda c: pp.dnv_burst_resistance(
                c["D"], c["t"], _pp_mat(c["smys"], c["smts"])
            ),
            "WallThicknessAnalyzer": lambda c: (
                wt.WallThicknessAnalyzer(
                    _geom(c), _mat(c), _loads(1.0), wt.DesignFactors()
                ).check_pressure_containment()[1]["p_b"]
                / 1e6
            ),
            "DnvStF101Strategy": strategy_pb(DnvStF101Strategy),
            "DnvStF201Strategy": strategy_pb(DnvStF201Strategy),
            "dnv_os_f201.bursting_resistance": lambda c: f201.bursting_resistance(
                c["D"], c["t"], _fy(c), ALPHA_U * c["smts"]
            ),
            "RigidPipe._burstResistance": lambda c: _rigid(c)._burstResistance(
                c["t"], (_fy(c), ALPHA_U * c["smts"])
            ),
            "DNVWallThickness": lambda c: _dnv_wall(c)._pressure_containment_allowable(
                c["t"]
            ),
        },
    )

    # DNV burst minimum wall, normal class (gamma_m 1.15, gamma_SC 1.138).
    def demand(c):
        return 0.6 * dnv_pb(c) / (1.15 * 1.138)

    _assert_agree(
        lambda c: pp.dnv_wall_thickness(
            demand(c) / pp.GAMMA_INC,
            0.0,
            c["D"],
            _pp_mat(c["smys"], c["smts"]),
            "normal",
            t_corr=0.0,
            fab_tol_pct=0.0,
        ),
        {
            "DNVWallThickness.get_burst_minimum_thickness": lambda c: _dnv_wall(
                c, 1.15, 1.138, demand(c)
            ).get_burst_minimum_thickness()
        },
    )

    # API RP 1111 (2009) Eqs. (4), (5): ln form at D/t <= 15, thin form above.
    def rp1111(c):
        return ppw.api_burst_pressure(c["D"], c["t"], _pp_mat(c["smys"], c["smts"]))

    members = {
        "api_combined_loading_internal_check": lambda c: (
            pp.api_combined_loading_internal_check(
                0.0, 0.0, 0.0, 0.0, c["D"], c["t"], _pp_mat(c["smys"], c["smts"])
            )["p_b"]
        ),
        "ApiRp1111Strategy": lambda c: (
            ApiRp1111Strategy()._check_burst(_geom(c), _mat(c), _loads(1.0))[1]["p_b"]
            / 1e6
        ),
        "rp1111_burst_pressure": lambda c: br.rp1111_burst_pressure(
            c["D"], c["smys"] + c["smts"], 15.0, c["t"]
        ),
    }
    for copy in COPIES:
        members[copy] = _copy_method(
            copy,
            "evaluate_burst_pressure_API_RP_1111",
            "API RP 1111-2009",
            "internal_pressure",
        )
    _assert_agree(rp1111, members)

    wall_members = {
        copy: _copy_method(
            copy,
            "evaluate_burst_minimum_thickness_API_RP_1111",
            "API RP 1111-2009",
            "internal_pressure",
            with_wall=False,
            pi=lambda c: 0.6 * rp1111(c),
        )
        for copy in COPIES
    }
    _assert_agree(
        lambda c: br.rp1111_required_wall(
            c["D"], c["smys"] + c["smts"], 15.0, 0.6 * rp1111(c)
        ),
        wall_members,
    )

    # API STD 2RD (2013) thick-wall form 0.45 (S + U) ln(D / (D - 2t)).
    def thick(c):
        return drp.burst_pressure_mpa(c["D"], c["t"], c["smys"], c["smts"])

    def legacy_burst(c):
        return legacy.APISTD2RDBurst(
            {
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
        )["Pb"]

    members = {
        "ApiStd2rdStrategy._check_burst": lambda c: (
            ApiStd2rdStrategy()._check_burst(_geom(c), _mat(c), _loads(1.0))[1]["p_b"]
            / 1e6
        ),
        "ApiStd2rdStrategy._check_combined": lambda c: (
            ApiStd2rdStrategy()._check_combined(_geom(c), _mat(c), _loads())[1]["p_b"]
            / 1e6
        ),
        "ApiRp2rdStrategy._check_burst": lambda c: (
            ApiRp2rdStrategy()._check_burst(_geom(c), _mat(c), _loads(1.0))[1]["p_b"]
            / 1e6
        ),
        "stress_calculations": lambda c: APISTD2RDCalculations.calculate_burst_pressure(
            c["D"], c["D"] - 2 * c["t"], c["smys"], c["smts"], 0.0
        ),
        "APISTD2RDBurst": legacy_burst,
    }
    for copy in COPIES:
        members[copy] = _copy_method(
            copy,
            "evaluate_burst_pressure_API_STD_2RD",
            "API STD 2RD-2013",
            "internal_pressure",
        )
    _assert_agree(thick, members)
    walls = {
        copy: _copy_method(
            copy,
            "evaluate_burst_minimum_thickness_API_STD_2RD",
            "API STD 2RD-2013",
            "internal_pressure",
            with_wall=False,
            pi=lambda c: 0.6 * thick(c),
        )
        for copy in COPIES
    }
    _assert_agree(
        lambda c: (
            0.5
            * c["D"]
            * (1 - math.exp(-0.6 * thick(c) / (0.45 * (c["smys"] + c["smts"]))))
        ),
        walls,
    )

    # Barlow 2 S t / D, design factors divided out; modified Barlow at transition 30.
    def barlow(c):
        return 2 * c["smys"] * c["t"] / c["D"]

    def pd_hoop(c):
        details = Pd80102Strategy()._check_hoop_stress(_geom(c), _mat(c), _loads(1.0))[
            1
        ]
        return details["sigma_allow"] / details["sigma_h"] / 0.72

    members = {
        "AsmeB314Strategy": lambda c: (
            AsmeB314Strategy()._check_burst(_geom(c), _mat(c), _loads(1.0))[1]["p_d"]
            / 1e6
            / 0.72
        ),
        "AsmeB318Strategy": lambda c: (
            AsmeB318Strategy()._check_burst(_geom(c), _mat(c), _loads(1.0))[1]["p_d"]
            / 1e6
            / 0.72
        ),
        "Iso13623Strategy": lambda c: (
            Iso13623Strategy()._check_pressure_containment(
                _geom(c), _mat(c), _loads(1.0)
            )[1]["p_d"]
            / 1e6
            * 1.39
        ),
        "Pd80102Strategy": pd_hoop,
        "barlow_burst_pressure": lambda c: br.barlow_burst_pressure(
            c["D"], c["smys"], 0.0, c["t"], 0.0
        ),
    }
    modified_asme = {}
    for name, module in COPIES.items():
        target = members if name == "asset_integrity" else modified_asme
        for method in ("ASMEB314InternalPressure", "ASMEB318InternalPressure"):
            target[f"{name}.{method}"] = lambda c, m=module, f=method: getattr(
                m.OtherMethodsTobeIncorporated, f
            )(
                {
                    "S": c["smys"],
                    "t": c["t"],
                    "D": c["D"],
                    "F": 1.0,
                    "WeldFactor": 1.0,
                    "T": 1.0,
                    "Pi": 0.0,
                    "Po": 0.0,
                }
            )["MaximumDesignPressure"]
    _assert_agree(barlow, members)
    # Both structural wrappers now use the modified denominator below D/t = 30.
    _assert_agree(
        lambda c: 2 * c["smys"] * c["t"] / (
            c["D"] if c["D"] / c["t"] >= 30 else c["D"] - c["t"]
        ),
        modified_asme,
    )

    modified = {
        copy: _copy_method(
            copy,
            "evaluate_burst_pressure_modified_burlow_equation",
            "ASME B31.4-2016",
            "internal_pressure",
            factors=1.0,
            transition=30.0,
        )
        for copy in COPIES
    }
    _assert_agree(
        lambda c: br.barlow_burst_pressure(c["D"], c["smys"], 30.0, c["t"], 0.0),
        modified,
    )

    # Different standards: API RP 1111 thin form against the 2RD ln form. They
    # coincide at D/t <= 15 and stay within 0.2 % above (RP 1111, Note 1 of Eq. 5).
    for c in CASES:
        ratio = rp1111(c) / thick(c)
        if c["D"] / c["t"] <= 15.0:
            assert ratio == pytest.approx(1.0, rel=REL)
        else:
            assert 0.998 < ratio <= 1.0 + REL
    for function, standard in (
        (ppw.api_burst_pressure, "API RP 1111 (2009)"),
        (br.rp1111_burst_pressure, "API RP 1111 (2009)"),
        (drp.burst_pressure_mpa, "API STD 2RD"),
        (APISTD2RDCalculations.calculate_burst_pressure, "API STD 2RD (2013)"),
        (cc.pressure_containment_resistance, "DNV-OS-F101"),
    ):
        source = inspect.getsource(inspect.getmodule(function))
        assert standard in source, (function.__qualname__, standard)


# ---------------------------------------------------------------------------
# Collapse
# ---------------------------------------------------------------------------
def test_collapse_members_agree():
    # DNV-OS-F101 (2013) collapse cubic, f_y = 0.96 SMYS, alpha_fab by route.
    def dnv_pc(c):
        return cc.collapse_pressure(
            c["D"],
            c["t"],
            _fy(c),
            c["E"],
            ovality=c["f0"],
            poisson_ratio=c["nu"],
            alpha_fab=c["alpha_fab"],
        )

    def terms_pa(c):
        p_el = 2 * c["E"] * 1e6 * (c["t"] / c["D"]) ** 3 / (1 - c["nu"] ** 2)
        return p_el, _fy(c) * 1e6 * c["alpha_fab"] * 2 * c["t"] / c["D"]

    def rigid(c):
        pipe = _rigid(c)
        pipe.collapse(c["t"], "test")
        return pipe.collapsePressure

    _assert_agree(
        dnv_pc,
        {
            "pipeline_pressure_dnv.dnv_collapse_pressure": lambda c: (
                ppd.dnv_collapse_pressure(
                    c["D"],
                    c["t"],
                    _pp_mat(c["smys"], c["smts"]),
                    f_0=c["f0"],
                    E=c["E"],
                    nu=c["nu"],
                    alpha_fab=c["alpha_fab"],
                )
            ),
            "F201 characteristic_collapse": lambda c: (
                _F201CollapseStrategy().characteristic_collapse(
                    _geom(c), _mat(c), c["t"], f_y=_fy(c) * 1e6
                )["p_c"]
                / 1e6
            ),
            "DNVWallThickness._collapse_pressure": lambda c: _dnv_wall(
                c
            )._collapse_pressure(c["t"]),
            "RigidPipe.collapse": rigid,
        },
    )
    # Bisection members: the same root at a fine tolerance, and within their
    # documented absolute tolerance of 1 Pa bracket (0.5 Pa) on the public path.
    solvers = {
        "DnvStF101Strategy": DnvStF101Strategy._solve_collapse_pressure,
        "WallThicknessAnalyzer": wt.WallThicknessAnalyzer._solve_collapse_pressure,
        "Iso13623Strategy": Iso13623Strategy._solve_collapse_pressure,
        "Pd80102Strategy": Pd80102Strategy._solve_collapse_pressure,
    }
    _assert_agree(
        dnv_pc,
        {
            name: (
                lambda c, s=solver: (
                    s(*terms_pa(c), c["f0"], c["D"], c["t"], tol=1e-6) / 1e6
                )
            )
            for name, solver in solvers.items()
        },
    )
    public = {
        "DnvStF101Strategy": lambda c: DnvStF101Strategy().characteristic_collapse(
            _geom(c), _mat(c), c["t"], f_y=_fy(c) * 1e6
        )["p_c"],
        "Iso13623Strategy": lambda c: Iso13623Strategy()._check_collapse(
            _geom(c), _mat(c, smys=_fy(c)), _loads()
        )[1]["p_c"],
        "Pd80102Strategy": lambda c: Pd80102Strategy()._check_collapse(
            _geom(c), _mat(c, smys=_fy(c) * c["alpha_fab"]), _loads()
        )[1]["p_c"],
    }
    for c in CASES:
        for name, member in public.items():
            assert abs(member(c) - dnv_pc(c) * 1e6) <= 0.5, (name, c["case"])

    # API RP 1111 (2009) Eqs. (10)-(12) shell form; API STD 2RD (2013) uses the same.
    def api_pc(c):
        return pp.api_collapse_pressure(c["D"], c["t"], c["smys"], E=c["E"], nu=c["nu"])

    def strategy_pc(strategy):
        return lambda c: (
            strategy()._check_collapse(_geom(c), _mat(c), _loads())[1]["p_c"] / 1e6
        )

    members = {
        "ApiRp1111Strategy": strategy_pc(ApiRp1111Strategy),
        "ApiRp2rdStrategy": strategy_pc(ApiRp2rdStrategy),
        "AsmeB314Strategy": strategy_pc(AsmeB314Strategy),
        "AsmeB318Strategy": strategy_pc(AsmeB318Strategy),
        "ApiStd2rdStrategy": lambda c: (
            ApiStd2rdStrategy()._collapse_pressures(_geom(c), _mat(c))[2] / 1e6
        ),
        "riser_joint_ffs": lambda c: (
            rjf.collapse_pressure_psi(
                c["D"] * M_TO_IN, c["t"] * M_TO_IN, c["smys"] * MPA_TO_PSI
            )["p_c_psi"]
            / MPA_TO_PSI
        ),
        "drilling_riser": lambda c: drp.collapse_pressure_mpa(
            c["D"], c["t"], c["smys"], e=c["E"], nu=c["nu"]
        ),
        # Corrected: used the inside diameter (27 % high at D/t = 10).
        "stress_calculations": lambda c: (
            APISTD2RDCalculations.calculate_collapse_pressure(
                c["D"], c["D"] - 2 * c["t"], c["t"], c["smys"], c["E"], c["nu"]
            )["combined_collapse"]
        ),
        "APISTD2RDCollapse": lambda c: legacy.APISTD2RDCollapse(
            {
                "S": c["smys"],
                "t": c["t"],
                "ID": c["D"] - 2 * c["t"],
                "OD": c["D"],
                "E": c["E"],
                "Poissionsratio": c["nu"],
                "alphafab": c["alpha_fab"],
            }
        )["Pc"],
    }
    for copy in COPIES:
        members[copy] = _copy_method(
            copy,
            "evaluate_collapse_pressure_API_STD_2RD",
            "API STD 2RD-2013",
            "external_pressure",
        )
    _assert_agree(api_pc, members)

    # API TR 5C3 (2008) by regime, in psi: the wrappers share well.tubulars.casing.
    def tr5c3(copy):
        def run(c):
            cfg = _cfg(c, "API TR 5C3-2018", "external_pressure")
            geometry = cfg["Outer_Pipe"]["Geometry"]
            for key in ("Nominal_OD", "Nominal_ID", "Design_WT"):
                geometry[key] *= M_TO_IN
            cfg["Outer_Pipe"]["Material"]["SMYS"] = c["smys"] * MPA_TO_PSI
            return (
                COPIES[copy]
                .API_TR_5C3(cfg, "Outer_Pipe", 0)
                .get_collapse_pressure(c["t"] * M_TO_IN)
            )

        return run

    _assert_agree(
        lambda c: casing.collapse_pressure(
            c["D"] * M_TO_IN, c["t"] * M_TO_IN, c["smys"] * MPA_TO_PSI
        )[0],
        {copy: tr5c3(copy) for copy in COPIES},
    )

    # Different standards state theirs: DNV cubic and the API shell form.
    for function, standard in (
        (cc.collapse_pressure, "DNV-OS-F101"),
        (pp.api_collapse_pressure, "API RP 1111"),
        (rjf.collapse_pressure_psi, "API RP 1111 (2009)"),
        (drp.collapse_pressure_mpa, "API STD 2RD"),
        (APISTD2RDCalculations.calculate_collapse_pressure, "API STD 2RD (2013)"),
        (legacy.APISTD2RDCollapse, "API STD 2RD (2013)"),
    ):
        stated = inspect.getsource(function) + (
            inspect.getmodule(function).__doc__ or ""
        )
        assert standard in stated, (function.__qualname__, standard)


# ---------------------------------------------------------------------------
# Propagation buckling
# ---------------------------------------------------------------------------
def test_propagation_members_agree():
    # DNV-OS-F101 (2013) Eq. 5.16, p_pr = 35 fy alpha_fab (t/D)^2.5, fy = 0.96 SMYS.
    def dnv_ppr(c):
        return cc.propagation_pressure(c["D"], c["t"], _fy(c), c["alpha_fab"])

    def rigid(c):
        pipe = _rigid(c)
        pipe.propagationBuckling(c["t"], "test")
        return pipe.propagationPressure

    _assert_agree(
        dnv_ppr,
        {
            # Corrected: used SMYS, 1 / 0.96 high. No fabrication input: SMYS x alpha_fab.
            "pipeline_pressure_dnv": lambda c: ppd.dnv_propagating_buckle_pressure(
                c["D"], c["t"], _pp_mat(c["smys"] * c["alpha_fab"], c["smts"])
            ),
            "DnvStF101Strategy": lambda c: (
                DnvStF101Strategy()._check_propagation_buckling(
                    _geom(c), _mat(c), _loads(), wt.DesignFactors()
                )[1]["p_pr"]
                / 1e6
            ),
            "DNVWallThickness": lambda c: _dnv_wall(c).get_propagation_pressure(c["t"]),
        },
    )
    # RigidPipe evaluates Eq. 5.16 only inside its range 15 < D/t < 45.
    inside = [c for c in CASES if 15 < c["D"] / c["t"] < 45]
    _assert_agree(dnv_ppr, {"RigidPipe": rigid}, cases=inside)
    assert all(rigid(c) is None for c in CASES if c not in inside)

    # p_pr = 24 S (t/D)^2.4: API RP 1111 (2009) Eq. (18) and the strategies of
    # ASME B31.4, B31.8, ISO 13623 and PD 8010-2, each stating its standard.
    def api_ppr(c):
        return pp.api_propagating_buckle_pressure(c["D"], c["t"], c["smys"])

    members = {
        strategy.__name__: (
            lambda c, s=strategy: (
                s()._check_propagation(_geom(c), _mat(c), _loads())[1]["p_pr"] / 1e6
            )
        )
        for strategy in (
            ApiRp1111Strategy,
            AsmeB314Strategy,
            AsmeB318Strategy,
            Iso13623Strategy,
            Pd80102Strategy,
        )
    }
    for copy in COPIES:
        members[copy] = _copy_method(
            copy,
            "evaluate_collapse_propagation_pressure_API_RP_1111",
            "API RP 1111-2009",
            "collapse_propagation",
        )
    _assert_agree(api_ppr, members)
    for strategy in (
        AsmeB314Strategy,
        AsmeB318Strategy,
        Iso13623Strategy,
        Pd80102Strategy,
    ):
        assert strategy.code_name in inspect.getsource(inspect.getmodule(strategy))

    # Propagation minimum wall, f_p = 0.80, for a plain external pressure (two
    # copies indexed it as a fluid column and failed) and for a fluid column.
    def demand(c):
        return 0.4 * api_ppr(c)

    def closed_form(c):
        return c["D"] * (demand(c) / 0.8 / 24.0 / c["smys"]) ** (1 / 2.4)

    for pressure in (
        demand,
        lambda c: {"fluid_density": demand(c) / 12.0 / 100.0, "fluid_column": 100.0},
    ):
        walls = {
            copy: _copy_method(
                copy,
                "evaluate_collapse_propagation_minimum_thickness_API_RP_1111",
                "API RP 1111-2009",
                "collapse_propagation",
                with_wall=False,
                pe=pressure,
                factors={"Fp": 0.8},
            )
            for copy in COPIES
        }
        _assert_agree(closed_form, walls)
