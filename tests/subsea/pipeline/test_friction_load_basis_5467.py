"""Pipe-soil friction states whether mass in water is a weight or a mass (PRO-139, #5467)."""

import pytest

from digitalmodel.subsea.pipeline.buckling_common import (
    G_STANDARD,
    CommonBucklingCaculations,
    submerged_weight_per_length,
)
from digitalmodel.subsea.pipeline.lateral_buckling import LateralBuckling
from digitalmodel.subsea.pipeline.upheaval_buckling import UpheavalBuckling


def _cfg(value, basis):
    soil = {"friction_coefficient": 0.5, "axial_breakout_friction_coeff": 0.5,
            "lateral_breakout_friction_coeff": 0.6}
    if basis is not None:
        soil["submerged_load_basis"] = basis
    return {"pipeline": {"pipe_properties": [], "soil": soil,
                         "system_properties": {"mass": {"water": {"with_internal_fluid": value}}}}}


def test_a_weight_per_length_is_used_as_the_normal_force():
    # 2.4 lb/in (lb/in^3 x in^2) = 2.4 lbf/in at standard gravity; mu 0.5 -> 1.2 lbf/in.
    for cls in (CommonBucklingCaculations, LateralBuckling, UpheavalBuckling):
        out = cls.get_friction_force(None, _cfg(2.4, "weight_per_length"))
        assert out["axial"] == pytest.approx(1.2, rel=1e-15)


def test_a_mass_in_kg_per_m_is_multiplied_by_g():
    # 120 kg/m x 9.80665 m/s2 = 1176.798 N/m; axial mu 0.5 -> 588.399 N/m,
    # lateral mu 0.6 -> 706.0788 N/m.
    assert submerged_weight_per_length(_cfg(120.0, "mass_kg_per_m")) == pytest.approx(1176.798, rel=1e-12)
    assert G_STANDARD == 9.80665
    out = LateralBuckling.get_friction_force(None, _cfg(120.0, "mass_kg_per_m"))
    assert out["axial"] == pytest.approx(588.399, rel=1e-12)
    assert out["lateral"] == pytest.approx(706.0788, rel=1e-12)


@pytest.mark.parametrize("basis", [None, "mass", "kg"])
def test_an_unstated_or_ambiguous_basis_is_refused(basis):
    for cls in (CommonBucklingCaculations, LateralBuckling, UpheavalBuckling):
        with pytest.raises(ValueError, match="submerged_load_basis"):
            cls.get_friction_force(None, _cfg(2.4, basis))
