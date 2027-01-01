"""Issue #8060: spreading resistance where a layer is wider than the layer feeding it.

Lee, Song, Au and Moran (1995) circular-equivalent model, worked step by step
below for one synthetic stack. All layer values are synthetic.
"""

import math

import numpy as np
import pytest

from digitalmodel.thermal.package_thermal import package_thermal_resistance_stack

DIE = {"name": "die", "thickness_mm": 0.5, "conductivity_w_mk": 100.0, "area_mm2": 100.0}
LID = {"name": "lid", "thickness_mm": 1.0, "conductivity_w_mk": 400.0, "area_mm2": 400.0}
SINK = {"rth_k_w": 0.5}


def _lee_avg(a_src_mm2, a_plate_mm2, t_mm, k, r_down):
    # Lee et al. (1995): a = sqrt(As/pi), b = sqrt(Ap/pi), eps = a/b, tau = t/b,
    # Bi = h b / k with h = 1 / (R_down Ap), lam = pi + 1/(sqrt(pi) eps),
    # Phi = (tanh(lam tau) + lam/Bi) / (1 + lam/Bi tanh(lam tau)),
    # psi_avg = 0.5 (1 - eps)^1.5 Phi and R_avg = psi_avg / (sqrt(pi) k a).
    a = math.sqrt(a_src_mm2 * 1e-6 / math.pi)
    b = math.sqrt(a_plate_mm2 * 1e-6 / math.pi)
    eps, tau = a / b, t_mm * 1e-3 / b
    h = 1.0 / (r_down * a_plate_mm2 * 1e-6)
    bi = h * b / k
    lam = math.pi + 1.0 / (math.sqrt(math.pi) * eps)
    th = math.tanh(lam * tau)
    phi = (th + lam / bi) / (1.0 + lam / bi * th)
    return 0.5 * (1.0 - eps) ** 1.5 * phi / (math.sqrt(math.pi) * k * a)


def test_spreading_in_lid_matches_lee_1995_by_hand():
    # Die 100 mm2 into a 400 mm2 lid: eps = 0.5, tau = 1 / 11.2838 = 0.088623,
    # h = 1 / (0.5 x 4e-4) = 5000 W/(m2 K), Bi = 5000 x 0.0112838 / 400 = 0.141047,
    # lam = 4.269972, tanh(0.378416) = 0.361331,
    # Phi = (0.361331 + 30.273750) / (1 + 30.273750 x 0.361331) = 2.565995,
    # sqrt(pi) a = sqrt(As) = 0.01 m, so R_sp = 0.5 x 0.353553 x 2.565995 / (400 x 0.01)
    # = 0.113402 K/W.
    r = package_thermal_resistance_stack(100.0, [DIE, LID], SINK, 25.0, 105.0,
                                         include_spreading=True)
    lid = r["layers"][1]
    assert lid["spreading_resistance_k_w"] == pytest.approx(0.113402, abs=5e-7)
    assert lid["spreading_resistance_k_w"] == pytest.approx(
        _lee_avg(100.0, 400.0, 1.0, 400.0, 0.5), rel=1e-12)
    one_d = 0.05 + 0.00625  # die 0.0005/(100 x 1e-4); lid 0.001/(400 x 4e-4)
    assert lid["resistance_k_w"] == pytest.approx(0.00625 + lid["spreading_resistance_k_w"],
                                                  rel=1e-12)
    assert r["theta_jc_k_w"] == pytest.approx(one_d + 0.113402, abs=5e-7)
    assert r["junction_temp_c"] == pytest.approx(25.0 + 100.0 * r["theta_ja_k_w"], rel=1e-12)
    assert r["layers"][0]["spreading_resistance_k_w"] == 0.0  # the die has no source below it
    assert "spreading resistance" not in r["not_established"]


def test_downstream_resistance_includes_later_layers_and_sink():
    tim2 = {"name": "TIM2", "thickness_mm": 0.1, "conductivity_w_mk": 4.0, "area_mm2": 400.0,
            "segment": "case_to_sink"}
    r = package_thermal_resistance_stack(100.0, [DIE, LID, tim2], SINK, 25.0, 105.0,
                                         include_spreading=True)
    # TIM2: 0.0001 / (4 x 4e-4) = 0.0625 K/W; downstream of the lid 0.0625 + 0.5.
    assert r["layers"][1]["spreading_resistance_k_w"] == pytest.approx(
        _lee_avg(100.0, 400.0, 1.0, 400.0, 0.5625), rel=1e-12)
    assert r["layers"][2]["spreading_resistance_k_w"] == 0.0  # same area as the lid


def test_equal_area_is_on_the_edge_and_adds_nothing():
    # 0.1 x 3 built the way a caller would: 0.30000000000000004 mm2 vs 0.3 mm2.
    die = dict(DIE, area_mm2=0.1 * 3)
    lid = dict(LID, area_mm2=0.3)
    r = package_thermal_resistance_stack(1.0, [die, lid], SINK, 25.0, 105.0,
                                         include_spreading=True)
    assert r["layers"][1]["spreading_resistance_k_w"] == 0.0


def test_default_keeps_one_dimensional_numbers():
    r = package_thermal_resistance_stack(100.0, [DIE, LID], SINK, 25.0, 105.0)
    assert r["theta_jc_k_w"] == pytest.approx(0.05625, rel=1e-12)
    assert "spreading resistance" in r["not_established"]
    assert "spreading_resistance_k_w" not in r["layers"][1]


def test_narrowing_layer_is_refused_with_spreading():
    narrow = dict(LID, area_mm2=50.0)
    with pytest.raises(ValueError, match="narrower"):
        package_thermal_resistance_stack(100.0, [DIE, narrow], SINK, 25.0, 105.0,
                                         include_spreading=True)


@pytest.mark.parametrize("flag", [1, 0, None, "yes", np.bool_(True), float("nan"),
                                  np.int32(1), 1 + 0j])
def test_include_spreading_must_be_a_python_bool(flag):
    with pytest.raises(ValueError, match="include_spreading"):
        package_thermal_resistance_stack(100.0, [DIE, LID], SINK, 25.0, 105.0,
                                         include_spreading=flag)


def test_numpy_integer_areas_work_with_spreading():
    die = dict(DIE, area_mm2=np.int32(100))
    lid = dict(LID, area_mm2=np.int32(400))
    r = package_thermal_resistance_stack(100.0, [die, lid], SINK, 25.0, 105.0,
                                         include_spreading=True)
    assert r["layers"][1]["spreading_resistance_k_w"] == pytest.approx(0.113402, abs=5e-7)
