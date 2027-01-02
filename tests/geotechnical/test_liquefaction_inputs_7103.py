# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""liquefaction worked by hand, and finding F35 (#7103, revision R).

Seed-Idriss simplified procedure as held in the module (Youd et al. 2001):
  rd     = 1 - 0.00765 z (z <= 9.15 m); 1.174 - 0.0267 z (<= 23 m);
           0.744 - 0.008 z (<= 30 m); 0.5 beyond
  CSR    = 0.65 (a_max/g) (sigma_v / sigma_v') rd
  CRR7.5 = 1/(34 - N) + N/135 + 50/(10 N + 45)^2 - 1/200, N = (N1)60cs < 30
  MSF    = 10^2.24 / Mw^2.56 (#9689);  FS = CRR7.5 / CSR x MSF x K_sigma

Synthetic profile (not a site or a published case), a_max 0.25 g, Mw 7.0:
  z = 6 m,  sigma_v 110 kPa, sigma_v' 70 kPa,  N 15: rd 0.9541
  z = 12 m, sigma_v 220 kPa, sigma_v' 130 kPa, N 25: rd 0.8536
  z = 25 m, sigma_v 460 kPa, sigma_v' 250 kPa, N 32: rd 0.544, CRR cap 2.0

F35: the public scalar checks read a boolean as a number (True as Mw 1 gives
MSF 174), returned NaN or 0.0 for a NaN or positive infinite magnitude or
sigma_v', NaN for NaN N and CRR 2.0 for positive infinite N, raised OverflowError for an integer too large for a float and
TypeError for text; assess_liquefaction returned a NaN factor of safety for a
NaN sigma_v', "fail" for a NaN required factor, and TypeError or KeyError for a
malformed layer list. Each is now ValueError.
"""

from datetime import datetime, timedelta
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.liquefaction import (
    assess_liquefaction,
    cyclic_resistance_ratio_75,
    cyclic_stress_ratio,
    magnitude_scaling_factor,
    stress_reduction_factor,
)

LAYERS = [
    {"depth_m": 6.0, "sigma_v_kpa": 110.0, "sigma_v_eff_kpa": 70.0, "N1_60cs": 15.0},
    {"depth_m": 12.0, "sigma_v_kpa": 220.0, "sigma_v_eff_kpa": 130.0, "N1_60cs": 25.0},
    {"depth_m": 25.0, "sigma_v_kpa": 460.0, "sigma_v_eff_kpa": 250.0, "N1_60cs": 32.0},
]
NAN, INF, BIG = math.nan, math.inf, 10**400


def test_stress_reduction_factor_by_hand():
    assert stress_reduction_factor(6.0) == pytest.approx(0.9541, rel=1e-12)
    assert stress_reduction_factor(12.0) == pytest.approx(0.8536, rel=1e-12)
    assert stress_reduction_factor(25.0) == pytest.approx(0.544, rel=1e-12)
    assert stress_reduction_factor(31.0) == 0.5


def test_crr_and_msf_by_hand():
    # N 15: 1/19 + 15/135 + 50/195^2 - 0.005
    assert cyclic_resistance_ratio_75(15.0) == pytest.approx(
        1 / 19 + 1 / 9 + 50 / 38025 - 0.005, rel=1e-12)
    assert cyclic_resistance_ratio_75(15.0) == pytest.approx(0.160058, abs=5e-7)
    assert cyclic_resistance_ratio_75(30.0) == 2.0
    assert magnitude_scaling_factor(7.0) == pytest.approx(10**2.24 / 7**2.56, rel=1e-12)
    assert magnitude_scaling_factor(7.0) == pytest.approx(1.192749, abs=5e-7)


def test_three_layer_profile_by_hand():
    result = assess_liquefaction(0.25, 7.0, LAYERS)
    msf = 10**2.24 / 7**2.56
    want_csr = [0.65 * 0.25 * 110 / 70 * 0.9541, 0.65 * 0.25 * 220 / 130 * 0.8536,
                0.65 * 0.25 * 460 / 250 * 0.544]
    want_crr = [1 / 19 + 1 / 9 + 50 / 195**2 - 0.005, 1 / 9 + 25 / 135 + 50 / 295**2 - 0.005, 2.0]
    for layer, csr, crr in zip(result.layers, want_csr, want_crr):
        assert layer.csr == pytest.approx(csr, rel=1e-12)
        assert layer.crr75 == pytest.approx(crr, rel=1e-12)
        assert layer.factor_of_safety == pytest.approx(crr / csr * msf, rel=1e-12)
    assert [x.liquefies for x in result.layers] == [True, False, False]
    assert result.governing_depth_m == 6.0
    assert result.governing_factor_of_safety == pytest.approx(0.783580, abs=5e-7)
    assert result.screening_status == "fail"


@pytest.mark.parametrize("block, key", [
    ("seismic", "magnitude"), ("seismic", "pga_g"),
    ("design", "required_factor_of_safety"), ("design", "k_sigma"),
])
def test_workflow_boolean_cannot_become_one(tmp_path, block, key):
    from digitalmodel.geotechnical.cfg_workflows import LiquefactionWorkflow

    case = {"seismic": {"pga_g": 0.25, "magnitude": 7.0}, "design": {}, "layers": LAYERS}
    case[block][key] = True
    with pytest.raises(ValueError, match=key):
        LiquefactionWorkflow().router({"liquefaction": case, "_config_dir_path": tmp_path})


def test_numpy_integer_gives_the_python_number_answer():
    assert magnitude_scaling_factor(np.int64(7)) == pytest.approx(magnitude_scaling_factor(7.0), rel=1e-15)
    assert type(magnitude_scaling_factor(np.int64(7))) is float
    assert stress_reduction_factor(np.float64(6.0)) == stress_reduction_factor(6.0)


@pytest.mark.parametrize("bad", [True, NAN, INF, BIG, "7"])
def test_f35_magnitude_is_refused(bad):
    with pytest.raises(ValueError, match="magnitude"):
        magnitude_scaling_factor(bad)


@pytest.mark.parametrize("bad", [True, BIG, "5"])
def test_f35_depth_is_refused(bad):
    with pytest.raises(ValueError, match="depth_m"):
        stress_reduction_factor(bad)


@pytest.mark.parametrize("bad", [True, NAN, INF, BIG, "15"])
def test_f35_blow_count_is_refused(bad):
    with pytest.raises(ValueError, match="n1_60cs"):
        cyclic_resistance_ratio_75(bad)


@pytest.mark.parametrize("name, bad", [
    ("sigma_v_eff_kpa", NAN), ("sigma_v_eff_kpa", INF), ("sigma_v_eff_kpa", "50"),
    ("pga_g", True), ("sigma_v_kpa", BIG), ("rd", True),
])
def test_f35_stress_ratio_input_is_refused(name, bad):
    args = dict(pga_g=0.25, sigma_v_kpa=110.0, sigma_v_eff_kpa=70.0, rd=0.9541)
    args[name] = bad
    with pytest.raises(ValueError, match=name):
        cyclic_stress_ratio(**args)


@pytest.mark.parametrize("name, bad", [
    ("pga_g", True), ("magnitude", NAN), ("required_factor_of_safety", NAN),
    ("required_factor_of_safety", True), ("k_sigma", BIG),
])
def test_f35_assess_scalar_is_refused(name, bad):
    args = dict(pga_g=0.25, magnitude=7.0, layers=LAYERS)
    args[name] = bad
    with pytest.raises(ValueError, match=name):
        assess_liquefaction(**args)


@pytest.mark.parametrize("key, bad", [
    ("sigma_v_eff_kpa", NAN), ("N1_60cs", True), ("depth_m", "6"),
])
def test_f35_layer_value_is_refused(key, bad):
    layer = dict(LAYERS[0], **{key: bad})
    with pytest.raises(ValueError, match=key):
        assess_liquefaction(0.25, 7.0, [layer])


@pytest.mark.parametrize("bad", [{"a": 1}, "layer", [1.0], [{"depth_m": 6.0}]])
def test_f35_malformed_layers_are_refused(bad):
    with pytest.raises(ValueError, match="layer"):
        assess_liquefaction(0.25, 7.0, bad)


@pytest.mark.parametrize("bad", [
    np.timedelta64(7), np.timedelta64(7, "ns"), 7j, "7m",
    np.timedelta64(1, "ns"), np.timedelta64(1, "D"), np.timedelta64("NaT"),
    np.datetime64("NaT"), np.datetime64("2026-01-01"), timedelta(days=1),
    datetime(2026, 1, 1), True, np.bool_(True), np.ma.masked,
    np.ma.array(7, mask=True), NAN, INF, None, 7 + 0j, np.complex128(7), "7x", "7",
])
def test_invalid_scalar_in_each_liquefaction_input(bad):
    # A duration of one nanosecond used to give Mw 1 and a false pass at 6 m.
    with pytest.raises(ValueError, match="magnitude"):
        assess_liquefaction(0.25, bad, LAYERS[:1])
    with pytest.raises(ValueError, match="magnitude"):
        magnitude_scaling_factor(bad)
    with pytest.raises(ValueError, match="depth_m"):
        stress_reduction_factor(bad)
    with pytest.raises(ValueError, match="n1_60cs"):
        cyclic_resistance_ratio_75(bad)
    stresses = dict(pga_g=0.25, sigma_v_kpa=110, sigma_v_eff_kpa=70, rd=0.9541)
    for key in stresses:
        with pytest.raises(ValueError, match=key):
            cyclic_stress_ratio(**{**stresses, key: bad})
    design = dict(pga_g=0.25, required_factor_of_safety=1.2, k_sigma=1.0)
    for key in design:
        with pytest.raises(ValueError, match=key):
            assess_liquefaction(magnitude=7, layers=LAYERS, **{**design, key: bad})
    for key in LAYERS[0]:
        with pytest.raises(ValueError, match=key):
            assess_liquefaction(0.25, 7, [LAYERS[0], {**LAYERS[1], key: bad}])


@pytest.mark.parametrize("key", LAYERS[0])
def test_missing_layer_column_is_refused(key):
    layers = [{k: v for k, v in row.items() if k != key} for row in LAYERS]
    with pytest.raises(ValueError, match=key):
        assess_liquefaction(0.25, 7, layers)


@pytest.mark.parametrize("kind", [np.int32, np.int64, np.uint64])
def test_numpy_integer_profile_keeps_hand_result(kind):
    layer = {key: kind(value) for key, value in LAYERS[0].items()}
    result = assess_liquefaction(0.25, kind(7), [layer], kind(1), kind(1))
    assert result.governing_factor_of_safety == pytest.approx(0.783580195606331, rel=1e-12)
    assert result.screening_status == "fail"
    assert cyclic_stress_ratio(kind(0), kind(110), kind(70), kind(1)) == 0.0


@pytest.mark.parametrize("edge, expected", [(9.15, 0.929695), (23, 0.56), (30, 0.5)])
def test_rd_just_above_cutoff_in_extended_precision(edge, expected):
    # FHWA HI-99-012, Eq. 8-1, evaluated on the deeper side of each step.
    z = np.nextafter(np.longdouble(edge), np.longdouble(31))
    assert stress_reduction_factor(z) == pytest.approx(expected, rel=1e-12)
    layer = dict(LAYERS[0], depth_m=z)
    assert assess_liquefaction(0.25, 7, [layer]).layers[0].rd == pytest.approx(expected, rel=1e-12)


def test_crr_just_below_cutoff_in_extended_precision():
    # Youd Eq. 4 approaches 1/4 + 2/9 + 50/345² - 1/200 from below.
    n = np.nextafter(np.longdouble(30), np.longdouble(0))
    assert cyclic_resistance_ratio_75(n) == pytest.approx(0.467642302037387, rel=1e-12)
    layer = dict(LAYERS[0], N1_60cs=n)
    result = assess_liquefaction(0.25, 7, [layer], required_factor_of_safety=3)
    assert result.layers[0].crr75 == pytest.approx(0.467642302037387, rel=1e-12)
    assert result.screening_status == "fail"
