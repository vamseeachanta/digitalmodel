"""Layer input errors name the layer (#7103 module report F3 and F8).

F3: a multilayer tuple of the wrong length raised Python's unpacking error.
F8: ``axial_capacity`` raised a bare ``KeyError: 'su_kpa'`` for a clay layer
without ``su_kpa``. Both now raise ``ValueError`` naming the 1-based layer.
Synthetic inputs only.
"""
from __future__ import annotations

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
