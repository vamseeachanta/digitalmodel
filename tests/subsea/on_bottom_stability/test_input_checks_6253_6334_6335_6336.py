# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Issues 6253, 6334, 6335 and 6336: hand-worked values, no licensed data.

Hand values use only geometry (pi/4 (OD^2 - ID^2) per layer, g = 9.81) and
the clause 3.6.4 formulas as the module states them. No table value is used:
C_H 2.5 and KC anchor 4 are the synthetic inputs of the module's own tests.
"""
import math

import numpy as np
import pytest

from digitalmodel.subsea.on_bottom_stability import dnv_rp_f109 as f109
from digitalmodel.subsea.on_bottom_stability import e305_simplified as e305

F109_BASE = dict(D_outer_m=0.508, t_wall_m=0.02, rho_steel_kg_m3=7850.0,
                 rho_coat_kg_m3=2825.0, t_coat_m=0.05, rho_contents_kg_m3=625.0,
                 rho_w_kg_m3=1025.0)

PIPE_BASE = dict(steel_od_m=0.508, wall_m=0.02, corrosion_allowance_m=0.0,
                 steel_density_kg_m3=7850.0, corrosion_coating_m=0.003,
                 corrosion_coating_density_kg_m3=1175.0, concrete_m=0.05,
                 concrete_density_kg_m3=2825.0, absorption_mass_fraction=0.0,
                 marine_growth_m=0.0, marine_growth_density_kg_m3=0.0,
                 field_joint_fraction=0.0, field_joint_m=0.0,
                 field_joint_density_kg_m3=0.0, contents_density_kg_m3=625.0,
                 added_mass_kg_m=0.0, water_density_kg_m3=1025.0)


def test_f109_weight_hand_value_unchanged():
    """Hand: D 0.508, ID 0.468, coated 0.608 m.

    D^2 - ID^2 = 0.03904, coated^2 - D^2 = 0.1116, ID^2 = 0.219024,
    coated^2 = 0.369664. Sum of rho*area/(pi/4):
    306.464 + 315.27 + 136.89 - 378.9056 = 379.7184 kg/m;
    x pi/4 x 9.81 = 2925.63 N/m.
    """
    assert f109.submerged_weight_per_meter(**F109_BASE) == pytest.approx(2925.63, rel=1e-5)


@pytest.mark.parametrize("field", sorted(F109_BASE))
@pytest.mark.parametrize("flag", [True, False, np.True_, np.False_])
def test_f109_weight_refuses_booleans_6334(field, flag):
    """Issue 6334: True read as 1.0 gave a 1 m diameter or 1 kg/m3 density."""
    with pytest.raises(ValueError, match=field):
        f109.submerged_weight_per_meter(**dict(F109_BASE, **{field: flag}))


def test_f109_other_functions_refuse_booleans_6334():
    """The shared input check guards every F109 function."""
    with pytest.raises(ValueError, match="C_H"):
        f109.absolute_peak_loads(1025, 0.5, 1.0, 10, 0.5, True, 1.0, 1, 1)
    with pytest.raises(ValueError, match="mu_soil"):
        f109.absolute_stability_check(1000, 100, 50, True, 1.0)


def test_f109_weight_overflow_is_value_error_6335():
    """Issue 6335: D 1e155 m is finite but D^2 overflows a float."""
    with pytest.raises(ValueError, match="overflow"):
        f109.submerged_weight_per_meter(**dict(F109_BASE, D_outer_m=1e155))


def test_e305_weight_overflow_is_value_error_6335():
    pipe = e305.Pipe(**dict(PIPE_BASE, steel_od_m=1e155))
    with pytest.raises(ValueError, match="overflow"):
        e305.weight_build_up(pipe, g=9.81)


def test_e305_weight_hand_value_unchanged():
    """Hand: OD 0.508, ID 0.468, coating OD 0.514, concrete OD 0.614 m.

    Areas/(pi/4): steel 0.03904, coating 0.006132, concrete 0.1128,
    contents 0.219024, displaced 0.376996 m2. Mass/(pi/4):
    306.464 + 7.2051 + 318.66 + 136.89 = 769.2191; less 1025 x 0.376996 =
    386.4209 gives 382.7982; x pi/4 x 9.81 = 2949.34 N/m.
    """
    result = e305.weight_build_up(e305.Pipe(**PIPE_BASE), g=9.81)
    assert result.submerged_weight_n_m == pytest.approx(2949.34, rel=1e-5)


@pytest.mark.parametrize("thickness,density,extra", [
    ("corrosion_coating_m", "corrosion_coating_density_kg_m3", {}),
    ("concrete_m", "concrete_density_kg_m3", {}),
    ("marine_growth_m", "marine_growth_density_kg_m3", {"marine_growth_m": 0.01}),
    ("field_joint_m", "field_joint_density_kg_m3",
     {"field_joint_m": 0.05, "field_joint_fraction": 0.1}),
])
def test_e305_refuses_zero_density_under_positive_thickness_6336(thickness, density, extra):
    """Issue 6336: zero concrete density gave 494.169 N/m, not a refusal."""
    with pytest.raises(ValueError, match=density):
        e305.Pipe(**dict(PIPE_BASE, **extra, **{density: 0.0}))


def test_e305_zero_density_allowed_for_absent_layer_6336():
    """A zero-thickness layer, or a joint with zero fraction, has no mass to lose."""
    pipe = e305.Pipe(**dict(PIPE_BASE, corrosion_coating_m=0.0,
                            corrosion_coating_density_kg_m3=0.0,
                            field_joint_m=0.05, field_joint_density_kg_m3=0.0))
    assert e305.weight_build_up(pipe, g=9.81).submerged_weight_n_m > 0


def test_low_kc_trend_is_the_published_formula_6253():
    """Issue 6253: the fall of F_H with growing U* is the formula, not the code.

    Clause 3.6.4 as the module states it: below the anchor,
    C_H = C_H_anchor x KC_anchor / KC with KC = U* T* / D, and
    Eq. (3.40) F_H = C_H x 0.5 rho D (U* + V*)^2. Then
    F_H = C_H_anchor KC_anchor D / (U* T*) x 0.5 rho D (U* + V*)^2,
    proportional to (U* + V*)^2 / U*, which falls as U* grows while U* < V*
    for any anchor coefficient held fixed in M*.

    Hand, issue cells (D 0.5 m, rho 1025, T* = 0.283 x 0.5 / 0.01910 s,
    V* 0.7902 m/s): Hs 0.5 m, U* 0.01910: KC 0.283, C_H 35.37,
    q = 256.25 x 0.80930^2 = 167.84 N/m, F_H = 5936 N/m.
    Hs 1.0 m, U* 0.03820: KC 0.565, C_H 17.69,
    q = 256.25 x 0.82840^2 = 175.85 N/m, F_H = 3110 N/m.
    """
    D, rho, V = 0.5, 1025.0, 0.7902
    T = 0.283 * D / 0.01910
    loads = []
    for U in (0.01910, 0.03820):
        C_H = f109.low_kc_horizontal_coefficient(U * T / D, 4.0, 2.5)
        loads.append(f109.absolute_peak_loads(rho, D, U, T, V, C_H, 1.5, 1, 1).horizontal_N_m)
    assert loads[0] == pytest.approx(5936, rel=1e-3)
    assert loads[1] == pytest.approx(3110, rel=1e-3)
    ratio = ((0.01910 + V) ** 2 / 0.01910) / ((0.03820 + V) ** 2 / 0.03820)
    assert loads[0] / loads[1] == pytest.approx(ratio, rel=1e-12)
    # With no current the same formula gives a load that rises with U*.
    still = [f109.absolute_peak_loads(rho, D, U, T, 0.0,
                                      f109.low_kc_horizontal_coefficient(U * T / D, 4.0, 2.5),
                                      1.5, 1, 1).horizontal_N_m for U in (0.01910, 0.03820)]
    assert still[1] > still[0]
    assert math.isfinite(loads[0])


@pytest.mark.parametrize("KC,anchor,C_H", [
    (1e-310, 4.0, 2.5),  # the issue's call: 10 / 1e-310 is past float max
    (np.float64(1e-310), np.float64(4.0), np.float64(2.5)),
    (1.0, 1e308, 10.0),  # 10 x 1e308 overflows before the division
])
def test_low_kc_overflow_is_refused_6253(KC, anchor, C_H):
    """Issue 6253: KC near zero gave C_H = inf, not an error."""
    with pytest.raises(ValueError, match="overflow"):
        f109.low_kc_horizontal_coefficient(KC, anchor, C_H)


def test_low_kc_int32_inputs_do_not_wrap_6253():
    """Hand: 5e4 x 5e4 / 1 = 2.5e9 > int32 max 2,147,483,647.

    int32 arithmetic wraps it to -1,794,967,296: a negative coefficient.
    """
    i = np.int32
    assert f109.low_kc_horizontal_coefficient(i(1), i(50000), i(50000)) == pytest.approx(2.5e9)
    assert f109.low_kc_horizontal_coefficient(i(2), i(4), i(3)) == pytest.approx(6)


@pytest.mark.parametrize("KC,anchor,C_H,expected", [
    (1e-300, 4.0, 2.5, 1e301),  # tiny but finite: 10 / 1e-300
    (1e-310, 4.0, 0.0, 0.0),  # a zero anchor coefficient stays zero
])
def test_low_kc_small_finite_results_kept_6253(KC, anchor, C_H, expected):
    assert f109.low_kc_horizontal_coefficient(KC, anchor, C_H) == pytest.approx(expected)


@pytest.mark.parametrize("bad", [math.nan, np.nan, math.inf, 0.0, -1.0])
def test_low_kc_refuses_nan_and_nonpositive_kc_6253(bad):
    with pytest.raises(ValueError, match="KC_extreme"):
        f109.low_kc_horizontal_coefficient(bad, 4.0, 2.5)
