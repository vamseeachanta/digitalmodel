# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""py_curves.assemble_py_family worked by hand, and finding F34 (#7103, revision Q).

Synthetic two-layer submerged clay, pile diameter D = 1 m:
  layer 0, 0-5 m:  su 20 kPa, gamma' 6 kN/m3, eps50 0.02, J 0.5
  layer 1, 5-15 m: su 40 kPa, gamma' 8 kN/m3, eps50 0.01, J 0.5
Matlock (OTC 1204, 1970), static: pu = min((3 su + sigma') D + J su z, 9 su D),
y50 = 2.5 eps50 D, p = 0.5 pu (y/y50)^(1/3), capped at pu.

  z = 2 m:  sigma' = 2 x 6 = 12 kPa; pu = min(72 + 20, 180) = 92 kN/m;
            y50 = 0.05 m; p(0.05) = 46 kN/m; p(1.0) = 92 kN/m (cap).
  z = 5 m:  the interface belongs to the deeper layer; sigma' = 5 x 6 = 30 kPa;
            pu = min(150 + 100, 360) = 250 kN/m; y50 = 0.025 m;
            p(0.05) = 0.5 x 250 x 2^(1/3) = 157.490131 kN/m.
  z = 10 m: sigma' = 30 + 5 x 8 = 70 kPa; pu = min(190 + 200, 360) = 360 kN/m
            (the 9 su D cap governs); p(0.05) = 180 x 2^(1/3) = 226.785789 kN/m.

F34: a layers, depths_m or displacements_m argument that is not a sequence
raised TypeError, and a layer that is not a ClayLayer raised AttributeError.
Both are now ValueError, as for the other py_curves input checks.
"""

import pytest

from digitalmodel.geotechnical.py_curves import ClayLayer, SoftClay, assemble_py_family

UPPER = SoftClay(su_kpa=20.0, effective_unit_weight_kn_m3=6.0, eps50=0.02, j=0.5)
LOWER = SoftClay(su_kpa=40.0, effective_unit_weight_kn_m3=8.0, eps50=0.01, j=0.5)
LAYERS = (ClayLayer(0.0, 5.0, UPPER, ("row-a",)), ClayLayer(5.0, 15.0, LOWER, ("row-b",)))
CUBE_ROOT_2 = 2 ** (1 / 3)


def family(**kw):
    args = dict(layers=LAYERS, depths_m=[2.0, 5.0, 10.0], diameter_m=1.0,
                displacements_m=[0.0, 0.05, 1.0])
    args.update(kw)
    return assemble_py_family(**args)


def test_two_layer_family_by_hand():
    result = family()
    assert result.depths_m == (2.0, 5.0, 10.0)
    assert result.layer_indices == (0, 1, 1)
    assert result.source_row_ids == (("row-a",), ("row-b",), ("row-b",))
    expected = ((0.0, 46.0, 92.0),
                (0.0, 125.0 * CUBE_ROOT_2, 250.0),
                (0.0, 180.0 * CUBE_ROOT_2, 360.0))
    for got, want in zip(result.resistance_arrays, expected):
        assert got == pytest.approx(want, rel=1e-12, abs=0)


def test_profile_bottom_is_inside():
    """z = 15 m, the final bottom: sigma' = 30 + 80 = 110 kPa; pu = 360 kN/m."""
    result = family(depths_m=[15.0], displacements_m=[0.0, 1.0])
    assert result.layer_indices == (1,)
    assert result.resistance_arrays == ((0.0, 360.0),)


@pytest.mark.parametrize("name, bad", [
    ("layers", None), ("layers", LAYERS[0]), ("depths_m", 5.0), ("depths_m", None),
    ("displacements_m", 0.05), ("displacements_m", None),
])
def test_f34_argument_that_is_not_a_sequence_is_refused(name, bad):
    with pytest.raises(ValueError, match=name):
        family(**{name: bad})


@pytest.mark.parametrize("bad", ["layer", 1.0, {"top_m": 0.0}])
def test_f34_layer_that_is_not_a_clay_layer_is_refused(bad):
    with pytest.raises(ValueError, match="ClayLayer"):
        family(layers=[bad])
