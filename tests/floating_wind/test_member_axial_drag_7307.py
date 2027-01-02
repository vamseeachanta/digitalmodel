"""Heave (axial) HydroDyn member drag as hull quadratic damping (#7307).

OpenFAST v4.1.0, Morison.f90 line 3941 (and 4301): the axial part of the
distributed member drag is ``0.5 AxCd rho pi R |dR/dl| |w| w`` with ``w`` the
relative velocity along the member axis. It acts only where the radius
changes. For a vertical member with ``R`` linear in ``z``,
``int R |dR/dz| dz = |R_top^2 - R_bottom^2| / 2``, so
``B33 = AxCd rho pi sum |D_top^2 - D_bottom^2| / 16`` below still water.
End-plate drag uses the joint AxCd, 0 on line 66 of all three r-test
HydroDyn files at dd5feaaa (not held in generator_data.yml, so not read here).
"""

import copy
import math

import numpy as np
import pytest

from digitalmodel.floating_wind import iti_barge_orcaflex_spec as barge
from digitalmodel.floating_wind import mit_nrel_tlp_orcaflex_spec as tlp
from digitalmodel.floating_wind import oc3_orcaflex_spec as oc3
from digitalmodel.floating_wind.oc3_orcaflex_spec import (
    member_axial_quadratic_damping,
    member_quadratic_damping,
)


def _oc3(axcd):
    _, data = oc3.load_sources()
    data = copy.deepcopy(data)
    data["hydrodynamics"]["member_simple_coefficients"]["value"]["SimplAxCd"] = axcd
    return data


def _one_member(z1, d1, z2, d2, axcd=1.0):
    data = _oc3(axcd)
    h = data["hydrodynamics"]
    h["member_joints"]["value"] = [[1, 0.0, 0.0, z1, 1, 0], [2, 0.0, 0.0, z2, 1, 0]]
    h["member_property_sets"]["value"] = [[1, d1, 0.0001], [2, d2, 0.0001]]
    h["members"]["value"] = [[1, 1, 2, 1, 2, 1, 0, 0.5, 1, 1, True]]
    return data


def test_oc3_taper_hand_value():
    # Taper 9.4 m at z = -12 to 6.5 m at z = -4; the columns have constant D.
    # 1.0 x 1.025 x pi x |6.5^2 - 9.4^2| / 16 = 1.025 pi 46.11 / 16 = 9.280019 kN/(m/s)^2
    hand = 1.025 * math.pi * 46.11 / 16
    assert hand == pytest.approx(9.280019, rel=1e-6)
    assert member_axial_quadratic_damping(_oc3(1.0), 1.025) == pytest.approx(hand, rel=1e-12)
    assert member_axial_quadratic_damping(_oc3(0.5), 1.025) == pytest.approx(hand / 2, rel=1e-12)


def test_source_rows_have_zero_heave_member_drag():
    # OC3: SimplAxCd 0. Barge and TLP: SimplAxCd 1.0 on one constant-diameter cylinder.
    _, data = oc3.load_sources()
    assert member_axial_quadratic_damping(data, 1.025) == 0.0
    for module in (barge, tlp):
        _, data = module.load_sources()
        assert data["hydrodynamics"]["member_simple_coefficients"]["value"]["SimplAxCd"] == 1.0
        assert member_axial_quadratic_damping(data, 1.025, marine_growth_depths=0) == 0.0


def test_member_crossing_still_water_is_cut_at_z0():
    # D 10 at z = -10 to D 6 at z = +10: D(0) = 8, |64 - 100| = 36.
    data = _one_member(-10.0, 10.0, 10.0, 6.0)
    assert member_axial_quadratic_damping(data, 1.025) == pytest.approx(
        1.025 * math.pi * 36 / 16, rel=1e-12)
    # Joint order reversed gives the same value; a member fully above water gives 0.
    assert member_axial_quadratic_damping(_one_member(10.0, 6.0, -10.0, 10.0), 1.025) == \
        pytest.approx(1.025 * math.pi * 36 / 16, rel=1e-12)
    assert member_axial_quadratic_damping(_one_member(0.0, 10.0, 5.0, 6.0), 1.025) == 0.0


def test_top_on_still_water_and_widening_taper():
    # Depth 15 * 0.2 m, D 6 at the keel widening to 8 at z = 0: |64 - 36| = 28.
    hand = 1.025 * math.pi * 28 / 16
    depth = 15 * 0.2
    assert member_axial_quadratic_damping(_one_member(-depth, 6.0, 0.0, 8.0), 1.025) == \
        pytest.approx(hand, rel=1e-12)
    # Top built from decimals, 0.1 * 3 - 0.3 = 5.6e-17 m above z = 0: cut at 0.
    top = 0.1 * 3 - 0.3
    assert top > 0.0
    got = member_axial_quadratic_damping(_one_member(-depth, 6.0, top, 8.0), 1.025)
    assert math.isclose(got, hand, rel_tol=1e-9)


def test_include_writes_heave_in_the_diagonal():
    quad = member_quadratic_damping(_oc3(1.0), 1.025, axial_drag="include")
    omit = member_quadratic_damping(_oc3(1.0), 1.025, axial_drag="omit")
    assert quad[2] == pytest.approx(1.025 * math.pi * 46.11 / 16, rel=1e-12)
    assert omit[2] == 0.0
    assert quad[:2] + quad[3:] == omit[:2] + omit[3:]
    with pytest.raises(ValueError, match="axial or marine-growth"):
        member_quadratic_damping(_oc3(1.0), 1.025)


def test_numpy_coefficient_accepted():
    hand = 1.025 * math.pi * 46.11 / 16
    assert member_axial_quadratic_damping(_oc3(np.int32(1)), 1.025) == pytest.approx(hand)
    assert member_axial_quadratic_damping(_oc3(np.float64(1.0)), 1.025) == pytest.approx(hand)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -1.0, True, np.bool_(True), None,
                                 "1.0", 1 + 0j])
def test_bad_axial_coefficient_refused(bad):
    with pytest.raises(ValueError, match="SimplAxCd"):
        member_axial_quadratic_damping(_oc3(bad), 1.025)


@pytest.mark.parametrize("bad", [math.nan, 0.0, -1.025, True, None, "1.025"])
def test_bad_density_refused(bad):
    with pytest.raises(ValueError):
        member_axial_quadratic_damping(_oc3(1.0), bad)


def test_missing_coefficient_refused():
    data = _oc3(1.0)
    del data["hydrodynamics"]["member_simple_coefficients"]["value"]["SimplAxCd"]
    with pytest.raises(ValueError, match="SimplAxCd"):
        member_axial_quadratic_damping(data, 1.025)


def test_barge_and_tlp_specs_write_heave_from_the_members():
    for module, build in ((barge, barge.build_iti_barge_spec), (tlp, tlp.build_mit_nrel_tlp_spec)):
        basis, data = module.load_sources()
        spec = build(basis, data)
        assert spec["fowt"]["hull"]["other_quadratic_damping"][2] == 0.0
        note = spec["fowt"]["source_note"]
        assert "heave drag is not represented" not in note
        assert "acts only where the member diameter changes" in note
        # A tapered member with SimplAxCd 1.0 now reaches the heave term.
        tapered = copy.deepcopy(data)
        tapered["hydrodynamics"]["member_property_sets"]["value"].append([9, 1.0, 0.0001])
        tapered["hydrodynamics"]["members"]["value"][0][4] = 9
        heave = build(basis, tapered)["fowt"]["hull"]["other_quadratic_damping"][2]
        assert heave > 0.0
