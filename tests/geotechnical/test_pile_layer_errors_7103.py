"""Layer input errors name the layer (#7103 module report F3 and F8).

F3: a multilayer tuple of the wrong length raised Python's unpacking error.
F8: ``axial_capacity`` raised a bare ``KeyError: 'su_kpa'`` for a clay layer
without ``su_kpa``. Both now raise ``ValueError`` naming the 1-based layer.
Synthetic inputs only.
"""
from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.geotechnical.pile_capacity import alpha_method_capacity_multilayer
from digitalmodel.geotechnical.piles import axial_capacity


@pytest.mark.parametrize("bad", [(10.0, 80.0), (10.0, 80.0, 200.0, 1.0)])
def test_multilayer_wrong_tuple_length_names_the_layer(bad):
    layers = [(20.0, 50.0, 100.0), bad]
    with pytest.raises(ValueError, match=r"layer 2 must be \(thickness_m, Su_kpa, sigma_v_kpa\)"):
        alpha_method_capacity_multilayer(1.0, layers, tip_condition="closed")


def test_multilayer_non_sequence_layer_names_the_layer():
    with pytest.raises(ValueError, match=r"layer 1 must be \(thickness_m, Su_kpa, sigma_v_kpa\)"):
        alpha_method_capacity_multilayer(1.0, [20.0], tip_condition="closed")


CLAY = {"type": "clay", "thickness_m": 10.0, "su_kpa": 50.0, "sigma_v_kpa": 100.0}


@pytest.mark.parametrize("missing", ["su_kpa", "sigma_v_kpa", "thickness_m", "type"])
def test_axial_capacity_missing_clay_key_names_the_layer(missing):
    second = {k: v for k, v in CLAY.items() if k != missing}
    with pytest.raises(ValueError, match=rf"layer 2 \(clay\) has no {missing}|layer 2 has no {missing}"):
        axial_capacity(1.0, 20.0, [dict(CLAY), second], tip_condition="closed")


def test_axial_capacity_non_mapping_layer_names_the_layer():
    with pytest.raises(ValueError, match="layer 1 must be a mapping"):
        axial_capacity(1.0, 10.0, [(10.0, 50.0, 100.0)], tip_condition="closed")


def test_axial_capacity_missing_sand_sigma_v_names_the_layer():
    sand = {"type": "sand", "thickness_m": 10.0, "relative_density": "medium dense"}
    with pytest.raises(ValueError, match=r"layer 2 \(sand\) has no sigma_v_kpa"):
        axial_capacity(1.0, 20.0, [dict(CLAY), sand], tip_condition="closed")


def test_complete_layers_unchanged():
    """Two equal clay layers give the one-layer value (validation adds no change)."""
    one = axial_capacity(1.0, 20.0, [dict(CLAY, thickness_m=20.0)], tip_condition="closed")
    two = axial_capacity(1.0, 20.0, [dict(CLAY), dict(CLAY)], tip_condition="closed")
    assert two.total_capacity_kn == pytest.approx(one.total_capacity_kn, rel=1e-12)


# --- #8408 after-merge read: F3 false passes and the F8 error contract. ---
# One 10 m clay layer, Su = 50 kPa, sigma_v' = 100 kPa, D = 1 m, closed tip.
# psi = 0.5, alpha = 0.5 * 0.5**-0.5 = 1/sqrt(2), f = 25 sqrt(2) kPa.
# Shaft pi * 1 * 10 * 25 sqrt(2); tip 9 * 50 * pi / 4 = 112.5 pi.
CLAY_10M_KN = math.pi * (250.0 * math.sqrt(2.0) + 112.5)  # 1464.149908... kN


@pytest.mark.parametrize("layer", [
    {10.0: None, 50.0: None, 100.0: None},  # the read's repro: 1464.149908 kN on main
    {10.0, 50.0, 100.0},                    # set iteration order cannot identify the soil values
    frozenset({10.0, 50.0, 100.0}),
    {10.0: 1, 50.0: 2, 100.0: 3}.keys(),
    np.array(1.0),                          # 0-d array: len() raised TypeError on main
    "abc",
])
def test_multilayer_refuses_unordered_or_non_sequence_layer(layer):
    with pytest.raises(ValueError, match=r"layer 1 must be \(thickness_m, Su_kpa, sigma_v_kpa\)"):
        alpha_method_capacity_multilayer(1.0, [layer], tip_condition="closed")


@pytest.mark.parametrize("layers", [
    [(10.0, 50.0, 100.0)],
    [[10.0, 50.0, 100.0]],
    [np.array([10.0, 50.0, 100.0])],
    np.array([[10.0, 50.0, 100.0]]),
    ((np.int64(10), np.int32(50), np.uint16(100)),),
])
def test_multilayer_keeps_supported_sequences(layers):
    result = alpha_method_capacity_multilayer(np.int64(1), layers, tip_condition="closed")
    assert result.total_capacity_kn == pytest.approx(CLAY_10M_KN, rel=1e-12)
    assert result.total_capacity_kn == pytest.approx(1464.149908, abs=1e-6)


BAD_VALUES = [
    math.nan, math.inf, None, True, np.bool_(True), np.timedelta64(10, "s"),
    datetime.timedelta(seconds=10), datetime.datetime(2026, 1, 1), datetime.date(2026, 1, 1),
    10 + 0j, "10", b"10", np.ma.masked, np.ma.array(10.0, mask=True), [10.0],
]


@pytest.mark.parametrize("position", [0, 1, 2])
@pytest.mark.parametrize("bad", BAD_VALUES, ids=repr)
def test_multilayer_refuses_unusable_layer_values(bad, position):
    second = [10.0, 50.0, 100.0]
    second[position] = bad
    with pytest.raises(ValueError, match=r"^layer 2 "):
        alpha_method_capacity_multilayer(
            1.0, [(10.0, 50.0, 100.0), tuple(second)], tip_condition="closed")


def test_multilayer_refuses_a_missing_or_empty_column():
    with pytest.raises(ValueError, match="layer 1 must be"):
        alpha_method_capacity_multilayer(1.0, np.array([[10.0, 50.0]]), tip_condition="closed")
    with pytest.raises(ValueError, match="layer 1 undrained_shear_strength_kpa must be finite"):
        alpha_method_capacity_multilayer(
            1.0, np.array([[10.0, np.nan, 100.0], [10.0, np.nan, 100.0]]), tip_condition="closed")
    for layers in ({"a": (10.0, 50.0, 100.0)}, np.array([10.0, 50.0, 100.0]), "layers"):
        with pytest.raises(ValueError, match="layers must be"):
            alpha_method_capacity_multilayer(1.0, layers, tip_condition="closed")


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.timedelta64(1, "s"), None, 1 + 0j, "1",
                                 datetime.timedelta(1)], ids=repr)
@pytest.mark.parametrize("name", ["D", "Nc", "wall_thickness_m"])
def test_multilayer_refuses_non_real_scalars(name, bad):
    kwargs = {"D": 1.0, "Nc": 9.0}
    if name == "wall_thickness_m" and bad is None:
        pytest.skip("None is the default: no wall given")
    kwargs[name] = bad
    if name != "wall_thickness_m":
        kwargs["tip_condition"] = "closed"
    D = kwargs.pop("D")
    with pytest.raises(TypeError, match=name):
        alpha_method_capacity_multilayer(D, [(10.0, 50.0, 100.0)], **kwargs)


def test_multilayer_refuses_nan_scalars_and_non_text_tip():
    with pytest.raises(ValueError, match="D must be finite"):
        alpha_method_capacity_multilayer(math.nan, [(10.0, 50.0, 100.0)], tip_condition="closed")
    with pytest.raises(TypeError, match="tip_condition"):
        alpha_method_capacity_multilayer(1.0, [(10.0, 50.0, 100.0)], tip_condition=np.array(1))


SAND = {"type": "sand", "thickness_m": 10.0, "sigma_v_kpa": 100.0}


@pytest.mark.parametrize("extra, message", [
    ({}, "a sand layer needs either relative_density or sand_parameters"),  # numbered since AF
    ({"sand_parameters": {}}, "sand_parameters needs exactly"),            # TypeError on main
    ({"sand_parameters": [0.3]}, "sand_parameters must be"),
    ({"sand_parameters": {"beta": 0.3, "limiting_friction_kpa": 25.0, "nq": 10.0,
                          "limiting_bearing_kpa": 800.0, "source": "x", "extra": 1}},
     "unknown \\['extra'\\]"),
    ({"relative_density": "dense", "sand_parameters": {}}, "needs either"),
    ({"relative_density": "loose"}, "has no values"),
    ({"relative_density": "dense", "phi_deg": 30.0}, "no longer used"),
])
def test_axial_capacity_sand_parameter_errors_name_the_layer(extra, message):
    with pytest.raises(ValueError, match=rf"^layer 2 \(sand\): .*{message}"):
        axial_capacity(1.0, 20.0, [dict(CLAY), dict(SAND, **extra)], tip_condition="closed")


@pytest.mark.parametrize("key", ["thickness_m", "sigma_v_kpa", "su_kpa"])
@pytest.mark.parametrize("bad", BAD_VALUES, ids=repr)
def test_axial_capacity_refuses_unusable_layer_values(bad, key):
    second = dict(CLAY, **{key: bad})
    with pytest.raises(ValueError, match=rf"^layer 2 \(clay\): {key} must be a finite number"):
        axial_capacity(1.0, 20.0, [dict(CLAY), second], tip_condition="closed")


def test_axial_capacity_layer_type_and_container_errors():
    with pytest.raises(ValueError, match="layer 2 type must be 'clay' or 'sand'"):
        axial_capacity(1.0, 20.0, [dict(CLAY), dict(CLAY, type="rock")], tip_condition="closed")
    with pytest.raises(ValueError, match="layer 1 type must be"):
        axial_capacity(1.0, 10.0, [dict(CLAY, type=np.array(["clay"]))], tip_condition="closed")
    with pytest.raises(ValueError, match="layers must be a list or tuple"):
        axial_capacity(1.0, 10.0, {"a": dict(CLAY)}, tip_condition="closed")


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.timedelta64(1, "s"), None, 1 + 0j, "1"],
                         ids=repr)
@pytest.mark.parametrize("name", ["pile_diameter_m", "pile_length_m", "wall_thickness_m"])
def test_axial_capacity_refuses_non_real_scalars(name, bad):
    kwargs = {"pile_diameter_m": 1.0, "pile_length_m": 10.0, "layers": [dict(CLAY)]}
    if name == "wall_thickness_m" and bad is None:
        pytest.skip("None is the default: no wall given")
    kwargs[name] = bad
    if name != "wall_thickness_m":
        kwargs["tip_condition"] = "closed"
    with pytest.raises(TypeError, match=name):
        axial_capacity(**kwargs)


def test_axial_capacity_refuses_non_bool_flag_and_non_text_tip():
    with pytest.raises(TypeError, match="validate must be a bool"):
        axial_capacity(1.0, 10.0, [dict(CLAY)], validate="yes", tip_condition="closed")
    with pytest.raises(TypeError, match="tip_condition"):
        axial_capacity(1.0, 10.0, [dict(CLAY)], tip_condition=1)


def test_axial_capacity_numpy_integers_give_the_hand_value():
    layer = {"type": "clay", "thickness_m": np.int64(10), "su_kpa": np.int32(50),
             "sigma_v_kpa": np.uint16(100)}
    result = axial_capacity(np.int64(1), np.int64(10), [layer], tip_condition="closed")
    assert result.total_capacity_kn == pytest.approx(CLAY_10M_KN, rel=1e-12)
