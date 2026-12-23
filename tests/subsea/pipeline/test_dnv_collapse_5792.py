"""DNV-OS-F101 (October 2013) Sec. 5 D401 collapse basis (#5792).

Hand calculation, D 0.3239 m, t 0.0159 m, SMYS 450 MPa, E 207000 MPa,
nu 0.3, f_0 0.005:
f_y = 450 x 0.96 = 432 MPa (Eq. 5.4); p_el = 53.81675 MPa;
p_p = 2 x 432 x 0.0159/0.3239 = 42.41309 MPa (Eq. 5.12, alpha_fab 1.0);
Eq. 5.13 root p_c = 36.29466 MPa (SMYS gave 37.41156 MPa, +3.1 %).
At 1500 m, p_e = 1025 x 9.81 x 1500 = 15.082875 MPa;
Eq. 5.10, normal class: U = 15.082875 / (36.29466 / (1.15 x 1.14)) = 0.54481
(the former gamma_inc x gamma_m x gamma_SC(1.138) divisor gave 0.5804).
"""

import pytest

from digitalmodel.subsea.pipeline.pipeline_pressure import (
    PipeMaterial,
    dnv_collapse_pressure,
    dnv_external_collapse_check,
)

MAT = PipeMaterial(name="X65", SMYS=450.0, SMTS=535.0)
PIPE = dict(D=0.3239, t=0.0159, mat=MAT)


def test_collapse_pressure_uses_fy():
    assert dnv_collapse_pressure(**PIPE) == pytest.approx(36.29466, rel=1e-6)


def test_external_collapse_utilisation_eq_5_10():
    result = dnv_external_collapse_check(depth=1500.0, **PIPE)
    assert result["p_water"] == pytest.approx(15.082875, rel=1e-12)
    assert result["p_allowable"] == pytest.approx(36.29466 / (1.15 * 1.14), rel=1e-6)
    assert result["utilization"] == pytest.approx(0.54481, rel=1e-5)


@pytest.mark.parametrize("safety_class, gamma_sc", [("low", 1.04), ("normal", 1.14), ("high", 1.26)])
def test_external_collapse_uses_other_limit_states_row(safety_class, gamma_sc):
    result = dnv_external_collapse_check(depth=1000.0, safety_class=safety_class, **PIPE)
    assert result["p_allowable"] == pytest.approx(result["p_c"] / (1.15 * gamma_sc), rel=1e-12)


def test_fabrication_factor_and_temperature_derating_reduce_plastic_term():
    """alpha_fab 0.85 (UOE) and 30 MPa de-rating are the same as f_y 0.85 x 0.96 x 420.

    That equals SMYS' = 0.85 x 420 = 357 MPa with no further factors."""
    reduced = dnv_collapse_pressure(**PIPE, alpha_fab=0.85, temp_derating=30.0)
    same = dnv_collapse_pressure(D=0.3239, t=0.0159, mat=PipeMaterial("X", 357.0, 535.0))
    assert reduced == pytest.approx(same, rel=1e-12)
    assert reduced < dnv_collapse_pressure(**PIPE)


@pytest.mark.parametrize("kwargs", [{"alpha_fab": 0.0}, {"alpha_fab": 1.2}, {"temp_derating": 450.0},
                                    {"temp_derating": -30.0}])
def test_invalid_fabrication_or_derating_rejected(kwargs):
    with pytest.raises(ValueError):
        dnv_collapse_pressure(**PIPE, **kwargs)
