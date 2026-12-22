# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Numerical regressions for the existing collapse interaction equation.

Sources (public, opened for this regression):
* EPRG, Deeper, Longer and Thicker: Challenges for the Design of Subsea
  Pipelines, June 2022, section 3.1, equation (3): interaction equation.
  https://www.eprg.net/fileadmin/EPRG_Dokumente/00222_Position_Paper_-_Final__EPRG__49__2_29_.pdf
* TU Delft, Local Buckling and Collapse of Thick Walled pipe, 2016,
  equations (3.9), (3.10): elastic and plastic component pressures.
  https://repository.tudelft.nl/file/File_09e16762-ff32-49eb-bff8-85cffa889063

Inputs below are chosen synthetic values, not standard material properties or
engineering acceptance limits. Relative tolerance 1e-10 is a numerical regression
criterion: substantially looser than binary64 rounding, tighter than the former
solver's relative bracket tolerance. These tests do not qualify design factors.
"""

import pytest

from digitalmodel.code_checks.dnv_os_f101 import collapse_pressure
from digitalmodel.subsea.pipeline.pipeline_pressure import (
    PipeMaterial,
    dnv_collapse_pressure,
    dnv_combined_loading_check,
    dnv_external_collapse_check,
)


@pytest.fixture
def synthetic_material():
    """Chosen strengths [MPa], not a standard grade: f_y = 0.96 SMYS = 350 MPa (#5792)."""
    return PipeMaterial(name="synthetic", SMYS=350.0 / 0.96, SMTS=400.0)


def test_default_ovality_exact_hand_root(synthetic_material):
    """Hand calculation using the module sources, not the implementation.

    Choose D=1 m, t=0.05 m, E=144000 MPa, nu=0, fy=350 MPa.
    Pel=2*144000*(0.05)^3=36 MPa; Pp=2*350*0.05=35 MPa.
    The existing default f0=0.005 gives C=36*35*0.005/0.05=126 MPa^2.
    At Pc=28 MPa: (28-36)*(28^2-35^2)=3528=28*126.
    On (0,35), (36-p)*(35^2-p^2)/p decreases strictly from infinity
    to zero, so 28 is the unique physical root in this interval.
    """
    actual = dnv_collapse_pressure(
        D=1.0,
        t=0.05,
        mat=synthetic_material,
        E=144000.0,
        nu=0.0,
    )
    assert actual == pytest.approx(28.0, rel=1e-10)


@pytest.mark.parametrize(
    "modulus, expected", [(144000.0, 35.0), (140000.0, 35.0), (80000.0, 20.0)]
)
def test_zero_ovality_lower_component(modulus, expected, synthetic_material):
    """At f0=0 the cubic factors, so the first positive root is min(Pel,Pp).

    D=1 m, t=0.05 m, nu=0 and fy=350 MPa give Pp=35 MPa.
    Pel=2*E*(0.05)^3: E=144000 gives 36 MPa (plastic governs);
    E=140000 gives 35 MPa (coincident roots);
    E=80000 gives 20 MPa (elastic governs). Expected roots: 35, 35 and 20.
    """
    actual = dnv_collapse_pressure(
        D=1.0,
        t=0.05,
        mat=synthetic_material,
        E=modulus,
        nu=0.0,
        f_0=0.0,
    )
    assert actual == pytest.approx(expected, rel=1e-10)


def test_issue_case_uses_fy_not_smys():
    """#5792: DNV-OS-F101 (October 2013) Eqs. 5.4 and 5.12, f_y = 0.96 SMYS.

    D=0.3239 m, t=0.0159 m, SMYS=450 MPa (f_y=432 MPa), E=207000 MPa,
    nu=0.3, f0=0.005 gives p_c = 36.2947 MPa (SMYS basis: 37.4116 MPa).
    code_checks.dnv_os_f101.collapse_pressure with f_y=432 MPa is the
    independent solver of the same cubic.

    Independent decimal substitution: Pel=2*207000*(159/3239)^3/(1-0.3^2)
    =53.81675131438836 MPa; Pp=2*432*159/3239=42.41309046001852 MPa;
    C=Pel*Pp*0.005*3239/159. g(p)=(p-Pel)*(p^2-Pp^2)-p*C gives
    g(36.2946552)=+0.0000267049 MPa^3 and g(36.2946553)=-0.0001718925 MPa^3,
    so the physical root lies strictly between these bounds.
    """
    mat = PipeMaterial(name="synthetic", SMYS=450.0, SMTS=450.0)
    actual = dnv_collapse_pressure(D=0.3239, t=0.0159, mat=mat)
    assert 36.2946552 < actual < 36.2946553
    assert actual == pytest.approx(36.2947, abs=1e-4)
    assert actual == pytest.approx(
        collapse_pressure(0.3239, 0.0159, 432.0, 207000.0), rel=1e-9
    )


def test_external_check_is_eq_5_10():
    """#5792: p_e <= p_c / (gamma_m gamma_SC), gamma_SC from the buckling row.

    Same pipe at 1500 m, normal class: U = p_e x 1.15 x 1.14 / 36.2947,
    about 0.5448 for p_e = 15.08 MPa; no gamma_inc.
    """
    mat = PipeMaterial(name="synthetic", SMYS=450.0, SMTS=450.0)
    result = dnv_external_collapse_check(1500.0, 0.3239, 0.0159, mat)
    assert result["p_allowable"] == pytest.approx(result["p_c"] / (1.15 * 1.14), rel=1e-12)
    assert result["utilization"] == pytest.approx(0.5448, abs=5e-4)


@pytest.mark.parametrize("ovality", [0.0, 0.005, 0.02])
def test_direct_consumers_share_corrected_root(ovality, synthetic_material):
    """Consumers must return the same root, without qualifying their other checks.

    The expected pressure is the independently established 28 MPa hand root
    for the external check's explicit inputs; other ovalities compare only
    consumer wiring. Depth/loads are synthetic zero-demand inputs.
    """
    external = dnv_external_collapse_check(
        depth=0.0,
        D=1.0,
        t=0.05,
        mat=synthetic_material,
        E=144000.0,
        nu=0.0,
        f_0=ovality,
    )
    if ovality == 0.005:
        assert external["p_c"] == pytest.approx(28.0, rel=1e-10)
    assert external["p_c"] == dnv_collapse_pressure(
        D=1.0,
        t=0.05,
        mat=synthetic_material,
        E=144000.0,
        nu=0.0,
        f_0=ovality,
    )
    combined = dnv_combined_loading_check(
        D=1.0,
        t=0.05,
        mat=synthetic_material,
        M_Sd=0.0,
        S_Sd=0.0,
        p_li=0.0,
        p_e=0.0,
        f_0=ovality,
    )
    assert combined["p_c"] == dnv_collapse_pressure(
        D=1.0,
        t=0.05,
        mat=synthetic_material,
        f_0=ovality,
    )


@pytest.mark.parametrize(
    "overrides",
    [
        {"D": 0.0},
        {"D": -1.0},
        {"D": float("inf")},
        {"t": 0.0},
        {"t": -0.05},
        {"t": 0.5},
        {"t": float("nan")},
        {"E": 0.0},
        {"E": float("inf")},
        {"nu": -1.0},
        {"nu": 1.0},
        {"nu": float("nan")},
        {"f_0": -0.005},
        {"f_0": float("nan")},
        {"f_0": float("inf")},
    ],
)
def test_invalid_inputs_cannot_define_physical_bracket(overrides, synthetic_material):
    """Finite positive components and nonnegative ovality define the root bracket.

    The geometry requires a positive bore (2*t<D); |nu|<1 keeps the elastic
    denominator positive. These are mathematical domain checks, not code limits.
    """
    inputs = dict(D=1.0, t=0.05, mat=synthetic_material, E=144000.0, nu=0.0)
    inputs.update(overrides)
    with pytest.raises(ValueError):
        dnv_collapse_pressure(**inputs)


@pytest.mark.parametrize("strength", [float("nan"), float("inf")])
def test_nonfinite_strength_rejected(strength):
    """Nonfinite component pressures cannot define a collapse root."""
    with pytest.raises(ValueError):
        mat = PipeMaterial(name="synthetic", SMYS=strength, SMTS=strength)
        dnv_collapse_pressure(D=1.0, t=0.05, mat=mat)
