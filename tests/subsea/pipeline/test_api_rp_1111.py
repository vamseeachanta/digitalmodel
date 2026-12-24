import pytest
import math
import numpy as np
from digitalmodel.subsea.pipeline.pipeline_pressure import (
    api_burst_pressure,
    api_collapse_pressure,
    api_external_collapse_check,
    api_combined_loading_external_check,
    api_combined_loading_internal_check,
    api_propagating_buckle_pressure,
    api_propagating_buckle_check,
    api_transition_water_depth,
    PipeMaterial,
)

def test_api_burst_pressure():
    # Example: OD=12.75", WT=0.5", X65 (SMYS=448.16, SMTS=530.9)
    # D/t = 12.75/0.5 = 25.5 > 15
    # p_b = 0.9 * (448.16 + 530.9) * 0.5 / (12.75 - 0.5)
    # p_b = 0.9 * 979.06 * 0.5 / 12.25 = 36.0 MPa
    D = 12.75 * 0.0254
    t = 0.5 * 0.0254
    mat = PipeMaterial(name="X65", SMYS=448.16, SMTS=530.9)
    pb = api_burst_pressure(D, t, mat)
    assert pb == pytest.approx(36.0, rel=1e-2)

    # Example D/t <= 15
    # WT = 1.0", D=12.75", D/t = 12.75
    # p_b = 0.45 * (448.16 + 530.9) * ln(12.75 / (12.75 - 2))
    # p_b = 0.45 * 979.06 * ln(12.75 / 10.75) = 440.57 * 0.170 = 75.1 MPa
    t2 = 1.0 * 0.0254
    pb2 = api_burst_pressure(D, t2, mat)
    assert pb2 == pytest.approx(75.1, rel=1e-2)

def test_api_collapse_pressure():
    # Example: OD=12.75", WT=0.5", X65
    # P_y = 2 * 448.16 * (0.5 / 12.75) = 35.15 MPa
    # P_e = 2 * 207000 * (0.5/12.75)^3 / (1-0.3^2) = 454945 * 6.04e-5 = 27.5 MPa
    # P_c = (35.15 * 27.5) / sqrt(35.15^2 + 27.5^2) = 966.6 / 44.63 = 21.66 MPa
    D = 12.75 * 0.0254
    t = 0.5 * 0.0254
    smys = 448.16
    pc = api_collapse_pressure(D, t, smys)
    assert pc == pytest.approx(21.66, rel=1e-2)

def test_api_external_collapse_check():
    D = 12.75 * 0.0254
    t = 0.5 * 0.0254
    smys = 448.16
    # p_allowable = 0.7 * 21.66 = 15.16 MPa
    # depth = 1000m => p_water ~ 10.0 MPa
    res = api_external_collapse_check(depth=1000.0, D=D, t=t, SMYS=smys)
    assert res["pass"] is True
    assert res["p_allowable"] == pytest.approx(15.16, rel=1e-2)

def test_api_combined_loading_external():
    D = 0.32385
    t = 0.0127
    smys = 448.16
    epsilon = 0.001
    pe = 10.0
    pi = 0.0
    
    # epsilon_b = t/2D = 0.0127 / 0.6477 = 0.0196
    # p_c = 21.66
    # Term 1: 3.33 * 0.001 / 0.0196 = 0.170
    # Term 2: 10.0 / (0.7 * 21.66) = 10.0 / 15.16 = 0.660
    # U = 0.170 + 0.660 = 0.83
    res = api_combined_loading_external_check(
        epsilon=epsilon, p_e=pe, p_i=pi, D=D, t=t, SMYS=smys,
        condition="installation"
    )
    assert res["pass"] is True
    assert res["utilization"] == pytest.approx(0.83, rel=1e-2)

@pytest.mark.parametrize("external_pressure", [0.0, 5.0])
def test_installation_strain_reversal_preserves_governing_utilization(external_pressure):
    for strain in (0.008, -0.008):
        result = api_combined_loading_external_check(
            epsilon=strain, p_e=external_pressure, p_i=0, D=0.5, t=0.02, SMYS=450,
        )
        # The installation bending term is 3.33 * 0.008 / (0.02 / (2 * 0.5)).
        expected = 1.332 + external_pressure / (0.7 * result["p_c"])
        assert result["utilization"] == pytest.approx(expected)
        assert result["pass"] is False


@pytest.mark.parametrize(("route", "factor"), [
    (" seamless ", 0.7), (" eRw ", 0.7), (" dSaW ", 0.6),
])
def test_manufacturing_route_in_external_pressure_checks(route, factor):
    pipe = dict(D=0.5, t=0.02, SMYS=450, manufacturing=route)
    collapse = api_external_collapse_check(depth=1500, **pipe)
    allowable = factor * collapse["p_c"]
    assert collapse["p_allowable"] == pytest.approx(allowable)

    combined = api_combined_loading_external_check(
        epsilon=0, p_e=collapse["p_water"], p_i=0, **pipe,
    )
    assert combined["utilization"] == pytest.approx(collapse["p_water"] / allowable)
    expected_pass = collapse["p_water"] <= allowable
    assert collapse["pass"] is expected_pass
    assert combined["pass"] is expected_pass


@pytest.mark.parametrize(("condition", "utilization"), [
    (" Installation ", 1.332), (" In-Place ", 0.8),
])
def test_condition_selects_bending_factor(condition, utilization):
    result = api_combined_loading_external_check(
        epsilon=0.008, p_e=0, p_i=0, D=0.5, t=0.02, SMYS=450, condition=condition,
    )
    assert result["utilization"] == pytest.approx(utilization)


def test_external_collapse_rejects_unknown_manufacturing():
    with pytest.raises(ValueError, match="manufacturing"):
        api_external_collapse_check(depth=1500, D=0.5, t=0.02, SMYS=450, manufacturing="DSWA")


@pytest.mark.parametrize(("field", "value"), [
    ("manufacturing", "DSWA"), ("condition", "instalation"),
])
def test_combined_external_rejects_unknown_selector(field, value):
    with pytest.raises(ValueError, match=field):
        api_combined_loading_external_check(
            epsilon=0.008, p_e=0, p_i=0, D=0.5, t=0.02, SMYS=450, **{field: value},
        )


PSI = 0.006894757  # MPa


@pytest.mark.parametrize(("outside_diameter_in", "wall_in", "smys_psi", "collapse_psi"), [
    (8.625, 0.875, 70_000, 13_889),
    (12.75, 0.562, 60_000, 3798),
    (8.625, 1.000, 65_000, 14_901),
])
def test_collapse_pressure_matches_annex_d(outside_diameter_in, wall_in, smys_psi, collapse_psi):
    """API RP 1111 (2009) Annex D, Table D.2, with the annex value E = 29e6 psi.

    The annex rounds Py and Pe to 1 psi before it combines them.
    """
    collapse = api_collapse_pressure(
        outside_diameter_in, wall_in, smys_psi * PSI, E=29.0e6 * PSI)
    assert collapse / PSI == pytest.approx(collapse_psi, rel=2e-4)


@pytest.mark.parametrize(("outside_diameter_in", "wall_in", "smys_psi", "net_psi", "limit_strain"), [
    (8.625, 0.875, 70_000, 1778, 0.0368),  # line 2 flowline
    (8.625, 1.000, 65_000, 1333, 0.0453),  # line 2 riser
])
def test_combined_external_matches_annex_d(outside_diameter_in, wall_in, smys_psi, net_psi, limit_strain):
    """API RP 1111 (2009) Annex D, Table D.4: strain at the Eq. (13) limit, ovality 0.5 %.

    The annex uses E = 29e6 psi and the function 207 GPa. That changes the result by
    less than 0.1 % for these thick pipes. The thin jacket pipes of the table are
    sensitive to E and are covered by the collapse pressure test above.
    """
    result = api_combined_loading_external_check(
        epsilon=limit_strain / 2.0, p_e=net_psi * PSI, p_i=0.0,
        D=outside_diameter_in * 0.0254, t=wall_in * 0.0254, SMYS=smys_psi * PSI,
        ovality=0.005, condition="in-place",
    )
    # The in-place factor 2.0 times half the limit strain puts the pipe on the limit.
    assert result["utilization"] == pytest.approx(1.0, abs=0.003)


def test_api_combined_loading_internal():
    mat = PipeMaterial(name="X65", SMYS=448.16, SMTS=530.9)
    D = 0.32385
    t = 0.0127
    pi = 20.0
    pe = 0.0
    Te = 500000.0 # 500 kN
    M = 100000.0 # 100 kNm
    
    # p_b = 36.0
    # Ty = 448.16 * pi * (0.32385 - 0.0127) * 0.0127 = 5.56 MN
    # Mp = 448.16 * (0.32385 - 0.0127)^2 * 0.0127 = 0.550 MNm
    # Term P: (20 / 36)^2 = 0.308
    # Term T: (0.5 / 5.56)^2 = 0.008
    # Term M: (0.1 / 0.55)^2 = 0.033
    # sqrt(0.3086 + 0.00809 + 0.0330) = sqrt(0.34969) = 0.5913
    # U = 0.5913 / 0.9 = 0.657
    res = api_combined_loading_internal_check(
        p_i=pi, p_e=pe, T_e=Te, M=M, D=D, t=t, mat=mat
    )
    assert res["pass"] is True
    assert res["utilization"] == pytest.approx(0.657, rel=1e-2)


# ---------------------------------------------------------------------------
# Propagating Buckle — API RP 1111 Section 4.3.2
# ---------------------------------------------------------------------------

def test_api_propagating_buckle_pressure():
    """API RP 1111 Eq. 4.3.2-1: p_p = 24 * SMYS * (t/D)^2.4."""
    D = 12.75 * 0.0254   # 0.32385 m
    t = 0.5 * 0.0254     # 0.0127 m
    smys = 448.16
    pp = api_propagating_buckle_pressure(D, t, smys)
    assert pp == pytest.approx(4.528, rel=1e-2)


def test_api_transition_water_depth():
    """Transition depth = p_p * 1e6 / (rho_sw * g)."""
    D = 12.75 * 0.0254
    t = 0.5 * 0.0254
    smys = 448.16
    depth = api_transition_water_depth(D, t, smys)
    assert depth == pytest.approx(450.4, rel=1e-2)


def test_api_propagating_buckle_check_pass():
    """At 200 m depth: p_water < p_p_allow -> no arrestors needed.

    Limit 0.80 x p_p = 0.80 x 4.52843 = 3.62275 MPa (API RP 1111 (2009) Eq. (18));
    p_water = 1025 x 9.81 x 200 / 1e6 = 2.01105 MPa (Pa to MPa); utilisation 0.5551. Before #5704 the
    check divided p_p by 1.3 and gave 0.577.
    """
    D = 12.75 * 0.0254
    t = 0.5 * 0.0254
    smys = 448.16
    res = api_propagating_buckle_check(depth=200.0, D=D, t=t, SMYS=smys)
    assert res["pass"] is True
    assert res["arrestors_required"] is False
    assert res["utilization"] == pytest.approx(0.5551, abs=2e-4)


def test_api_propagating_buckle_check_fail():
    """At 600 m depth: p_water > p_p_allow -> arrestors required."""
    D = 12.75 * 0.0254
    t = 0.5 * 0.0254
    smys = 448.16
    res = api_propagating_buckle_check(depth=600.0, D=D, t=t, SMYS=smys)
    assert res["pass"] is False
    assert res["arrestors_required"] is True


def test_burst_requires_positive_inside_diameter():
    """API RP 1111 §4.3.1 logarithm requires D - 2t > 0."""
    with pytest.raises(ValueError, match="inside diameter"):
        api_burst_pressure(0.0625, 0.03125, PipeMaterial("X65", 448.16, 530.9))


# Fail-open audit 2026-12-22: with t >= D/2 the t/D terms inflated p_c and p_p,
# so a 3000 m case that fails at t = 20.6 mm passed at t = D (utilisation 0.0036).
from digitalmodel.subsea.pipeline import pipeline_pressure as _pp  # noqa: E402

_D_AUDIT = 0.3239


@pytest.mark.parametrize("t", [_D_AUDIT / 2.0, _D_AUDIT, 1.0])
@pytest.mark.parametrize("call", [
    lambda t: _pp.api_collapse_pressure(_D_AUDIT, t, 450.0),
    lambda t: _pp.api_propagating_buckle_pressure(_D_AUDIT, t, 450.0),
    lambda t: _pp.api_external_collapse_check(3000.0, _D_AUDIT, t, 450.0),
    lambda t: _pp.api_propagating_buckle_check(3000.0, _D_AUDIT, t, 450.0),
    lambda t: _pp.api_transition_water_depth(_D_AUDIT, t, 450.0),
    lambda t: _pp.api_arrestor_limit(_D_AUDIT, t, 450.0),
])
def test_wall_of_half_diameter_or_more_is_refused(call, t):
    with pytest.raises(ValueError, match="less than D/2"):
        call(t)


@pytest.mark.parametrize("D, t", [(-_D_AUDIT, 0.0206), (_D_AUDIT, -0.0206), (float("nan"), 0.0206)])
def test_propagating_buckle_pressure_refuses_bad_geometry(D, t):
    """A negative D used to return a complex pressure; NaN returned NaN."""
    with pytest.raises(ValueError):
        _pp.api_propagating_buckle_pressure(D, t, 450.0)


def test_valid_wall_still_fails_at_depth():
    res = _pp.api_propagating_buckle_check(3000.0, _D_AUDIT, 0.0206, 450.0)
    assert res["pass"] is False
    assert res["utilization"] > 1.0


# Issue 6195: Eq. (13) is limited to D/t <= 50, as in slay_bending_check.
_EQ13_PIPE = dict(epsilon=0.0005, p_e=2.0, p_i=0.0, t=0.01, SMYS=450.0,
                  ovality=0.005, condition="installation", manufacturing="seamless")


def test_combined_external_accepts_d_over_t_at_limit():
    result = api_combined_loading_external_check(D=0.50, **_EQ13_PIPE)
    assert result["utilization"] == pytest.approx(1.0642, rel=1e-4)


@pytest.mark.parametrize("D", [0.51, 1.00, np.int32(1), np.float32(0.6)])
def test_combined_external_refuses_d_over_t_above_50(D):
    with pytest.raises(ValueError, match="D/t must not exceed 50"):
        api_combined_loading_external_check(D=D, **_EQ13_PIPE)


def test_combined_external_d_over_t_limit_matches_slay_bending_check():
    from digitalmodel.subsea.pipeline import api_rp_1111_installation as inst
    from digitalmodel.subsea.pipeline import pipeline_pressure as pp

    assert pp.API_EQ13_MAX_D_OVER_T == inst.MAX_D_OVER_T == 50.0


@pytest.mark.parametrize("t", [float("nan"), np.int32(0)])
def test_combined_external_bad_wall_still_refused(t):
    pipe = dict(_EQ13_PIPE, t=t)
    with pytest.raises(ValueError):
        api_combined_loading_external_check(D=0.5, **pipe)
