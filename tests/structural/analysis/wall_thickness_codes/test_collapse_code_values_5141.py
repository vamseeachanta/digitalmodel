"""Collapse pressures of one pipe against the code text (#5141).

Pipe: 508 mm x 22.2 mm, X65 (450 MPa), E = 207 GPa, nu = 0.3, ovality 0.5 %, no
corrosion allowance. The expected values come from the cubic roots and formulas
below, not from the production solver.

API RP 1111, 4th edition (2009), 4.3.2.1:
    p_y = 2 S t/D = 39.331 MPa; p_el = 2 E (t/D)^3/(1 - nu^2) = 37.970 MPa
    p_c = p_y p_el / sqrt(p_y^2 + p_el^2) = 27.317 MPa; times 0.7 or 0.6.
DNV-OS-F101 (2013), Sec. 5: Eqs. 5.10 to 5.13 on t1, f_y = 0.96 x 450 MPa
(Table 5-4), alpha_fab from Table 5-5, gamma_m 1.15, gamma_SC 1.14 (Table 5-3).
"""

import numpy as np
import pytest

from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    FabricationType,
    PipeGeometry,
    PipeMaterial,
    SafetyClass,
    WallThicknessAnalyzer,
)
from digitalmodel.structural.analysis.wall_thickness_codes.api_rp_1111 import collapse_factor

D, T, SMYS, E = 0.508, 0.0222, 450e6, 207e9


def analyzer(code, fabrication, tolerance=0.0, safety_class=SafetyClass.MEDIUM):
    return WallThicknessAnalyzer(
        PipeGeometry(D, T, fabrication_tolerance=tolerance),
        PipeMaterial("X65", SMYS, 535e6, youngs_modulus=E, fabrication_type=fabrication),
        DesignLoads(external_pressure=10e6),
        DesignFactors(safety_class),
        code,
    )


def allowable_mpa(details):
    return details["p_c_design"] / 1e6


@pytest.mark.parametrize(
    "fabrication, factor, expected",
    [
        (FabricationType.SEAMLESS, 0.7, 19.12),
        (FabricationType.ERW, 0.7, 19.12),
        (FabricationType.UOE, 0.6, 16.39),
        (FabricationType.UO, 0.6, 16.39),
        (FabricationType.TRB, 0.6, 16.39),
    ],
)
def test_api_rp_1111_collapse_follows_the_manufacturing_route(fabrication, factor, expected):
    run = analyzer(DesignCode.API_RP_1111, fabrication)
    details = run.perform_analysis().details["collapse"]
    assert details["f_c"] == factor
    assert allowable_mpa(details) == pytest.approx(expected, abs=0.005)
    assert run.check_api_collapse() == (details["utilisation"], details)


@pytest.mark.parametrize("unknown", ["seamless", None, 3, []])
def test_api_rp_1111_refuses_an_unknown_route(unknown):
    with pytest.raises(ValueError, match="No API RP 1111 collapse factor"):
        collapse_factor(unknown)


@pytest.mark.parametrize(
    "fabrication, tolerance, alpha_fab, expected",
    [
        (FabricationType.UOE, 0.001 / T, 0.85, 18.63),  # 1 mm tolerance
        (FabricationType.SEAMLESS, 0.125, 1.0, 16.50),
    ],
)
def test_f101_collapse_uses_t1_alpha_u_and_table_5_5(fabrication, tolerance, alpha_fab, expected):
    run = analyzer(DesignCode.DNV_ST_F101, fabrication, tolerance)
    details = run.perform_analysis().details["collapse"]
    t1 = T * (1 - tolerance)
    elastic = 2 * E * (t1 / D) ** 3 / (1 - 0.3**2) / 1e6
    plastic = 0.96 * SMYS * alpha_fab * 2 * t1 / D / 1e6
    coupling = elastic * plastic * 0.005 * D / t1
    roots = np.roots([1, -elastic, -(plastic**2) - coupling, elastic * plastic**2])
    p_c = min(root.real for root in roots if abs(root.imag) < 1e-9 and root.real > 0)
    assert details["t1"] == pytest.approx(t1)
    assert details["p_c"] / 1e6 == pytest.approx(p_c, abs=1e-5)
    assert allowable_mpa(details) == pytest.approx(p_c / 1.15 / 1.14, abs=1e-5)
    assert allowable_mpa(details) == pytest.approx(expected, abs=0.005)
    assert run.check_collapse() == (details["utilisation"], details)


def test_f101_propagation_uses_t2_and_alpha_u():
    # 35 x 0.96 x 450 x 0.85 x (22.2/508)^2.5 = 5.130 MPa; the 12.5 % tolerance
    # is not deducted. Design value: / (1.15 x 1.14).
    run = analyzer(DesignCode.DNV_ST_F101, FabricationType.UOE, 0.125)
    details = run.perform_analysis().details["propagation_buckling"]
    expected = 35 * 0.96 * 450 * 0.85 * (22.2 / 508) ** 2.5
    assert details["t2"] == T
    assert details["p_pr"] / 1e6 == pytest.approx(expected)
    assert details["p_pr_design"] / 1e6 == pytest.approx(expected / 1.15 / 1.14)
    assert run.check_propagation_buckling() == (details["utilisation"], details)


def test_combined_loading_keeps_the_average_wall():
    # The combined criterion uses t2 (Sec. 5 C401), so its p_c does not change
    # with the fabrication tolerance while the system-collapse p_c does.
    runs = [
        analyzer(DesignCode.DNV_ST_F101, FabricationType.SEAMLESS, tolerance)
        for tolerance in (0.0, 0.125)
    ]
    combined = [run.check_combined_loading()[1]["p_c"] for run in runs]
    collapse = [run.check_collapse()[1]["p_c"] for run in runs]
    assert combined[0] == combined[1] == pytest.approx(collapse[0])
    assert collapse[1] < collapse[0]


@pytest.mark.parametrize(
    "safety_class, gamma", [(SafetyClass.LOW, 1.04), (SafetyClass.MEDIUM, 1.14), (SafetyClass.HIGH, 1.26)]
)
def test_f101_collapse_takes_the_other_limit_states_row(safety_class, gamma):
    run = analyzer(DesignCode.DNV_ST_F101, FabricationType.SEAMLESS, safety_class=safety_class)
    assert run.check_collapse()[1]["gamma_sc"] == gamma
    assert run.check_propagation_buckling()[1]["gamma_sc"] == gamma


@pytest.mark.parametrize(
    "fabrication, value", [("trb", 0.93), ("erw", 0.93), ("uo", 0.93), ("uoe", 0.85), ("seamless", 1.0)]
)
def test_fabrication_factor_table_5_5(fabrication, value):
    config = {"smys": SMYS, "smts": 535e6, "fabrication_type": fabrication}
    assert PipeMaterial.from_config(config).alpha_fab == value
    with pytest.raises(ValueError):
        PipeMaterial.from_config({**config, "fabrication_type": "unknown"})
