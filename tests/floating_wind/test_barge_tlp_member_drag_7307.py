"""HydroDyn member drag of the ITI barge and MIT/NREL TLP as hull quadratic damping (#7307).

Hand values: strip-theory drag 0.5 rho Cd D |v| v on the one vertical member
cylinder from its bottom joint to still water (z = 0), the hull moving in calm
water about its origin. Surge/sway 0.5 rho Cd D h; roll/pitch
0.5 rho Cd D h^4 / 4. rho 1.025 te/m^3 (WtrDens 1025 kg/m^3).
Member inputs: OpenFAST/r-test dd5feaaa HydroDyn files, member joints lines
71-72, property set line 77, simple coefficients line 85; NMGDepths 0 on
line 116 (no marine growth, so the MG coefficients are unused).
"""

import copy

import pytest

from digitalmodel.floating_wind import iti_barge_orcaflex_spec as barge
from digitalmodel.floating_wind import mit_nrel_tlp_orcaflex_spec as tlp
from digitalmodel.floating_wind.oc3_orcaflex_spec import member_quadratic_damping


def _hand(rho, cd, d, h):
    k = 0.5 * rho * cd
    return [k * d * h, k * d * h, 0.0, k * d * h ** 4 / 4, k * d * h ** 4 / 4, 0.0]


@pytest.mark.parametrize("module, build, cd, d, h", [
    (barge, barge.build_iti_barge_spec, 1.0, 45.1352, 4.0),
    (tlp, tlp.build_mit_nrel_tlp_spec, 0.6, 18.0, 47.89),
])
def test_member_drag_is_written_as_hull_quadratic_damping(module, build, cd, d, h):
    basis, data = module.load_sources()
    spec = build(basis, data)
    quad = spec["fowt"]["hull"]["other_quadratic_damping"]
    assert quad == pytest.approx(_hand(1.025, cd, d, h), rel=1e-12)


def test_barge_spot_values():
    basis, data = barge.load_sources()
    quad = barge.build_iti_barge_spec(basis, data)["fowt"]["hull"]["other_quadratic_damping"]
    # 0.5125 x 45.1352 x 4 = 92.52716 kN/(m/s)^2; 0.5125 x 45.1352 x 64 = 1480.43456 kN.m/(rad/s)^2
    assert quad[0] == pytest.approx(92.52716, rel=1e-9)
    assert quad[4] == pytest.approx(1480.43456, rel=1e-9)


def test_source_notes_name_the_axial_drag_departure():
    for module, build in ((barge, barge.build_iti_barge_spec), (tlp, tlp.build_mit_nrel_tlp_spec)):
        basis, data = module.load_sources()
        note = build(basis, data)["fowt"]["source_note"]
        assert "is not modelled, so viscous damping" not in note
        assert "SimplAxCd 1.0" in note and "acts only where the member diameter changes" in note


def test_oc3_default_still_refuses_axial_and_marine_growth_drag():
    _, data = barge.load_sources()
    with pytest.raises(ValueError, match="axial or marine-growth"):
        member_quadratic_damping(data, 1.025)
    # Marine growth is refused unless the caller states there are no MG depths.
    grown = copy.deepcopy(data)
    with pytest.raises(ValueError, match="marine-growth"):
        member_quadratic_damping(grown, 1.025, axial_drag="omit")
    quad = member_quadratic_damping(grown, 1.025, axial_drag="omit", marine_growth_depths=0)
    assert quad[0] == pytest.approx(92.52716, rel=1e-9)
    with pytest.raises(ValueError, match="axial_drag"):
        member_quadratic_damping(grown, 1.025, axial_drag="keep", marine_growth_depths=0)
