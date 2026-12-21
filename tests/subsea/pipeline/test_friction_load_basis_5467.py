"""Pipe-soil friction states whether mass in water is a weight or a mass (PRO-139, #5467)."""

import pytest

from digitalmodel.subsea.pipeline.buckling_common import (
    G_STANDARD,
    N_PER_M_PER_LBF_PER_IN,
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


def test_a_mass_in_kg_per_m_is_converted_to_lbf_per_in():
    # 120 kg/m x 9.80665 m/s2 = 1176.798 N/m; 1 lbf/in = 4.4482216152605/0.0254
    # = 175.1268352464 N/m, so 6.719769 lbf/in. Codex review on #5477: the
    # consumers work in lbf/in, so N/m must not reach them.
    weight = submerged_weight_per_length(_cfg(120.0, "mass_kg_per_m"))
    assert weight * N_PER_M_PER_LBF_PER_IN == pytest.approx(1176.798, rel=1e-12)
    assert weight == pytest.approx(1176.798 / 175.1268352464, rel=1e-10)
    assert G_STANDARD == 9.80665
    out = LateralBuckling.get_friction_force(None, _cfg(120.0, "mass_kg_per_m"))
    assert out["axial"] == pytest.approx(0.5 * weight, rel=1e-12)
    assert out["lateral"] == pytest.approx(0.6 * weight, rel=1e-12)


def test_upheaval_trench_model_adds_the_si_mass_in_lbf_per_in():
    # The trench model adds the pipe weight to the burial resistance in lbf/in
    # (Codex review on #5477: N/m was added, about 206,089 N/m once reported).
    from tests.subsea.pipeline.test_upheaval_effective_force_5172 import burial_cfg

    cfg = burial_cfg(2.0)
    cfg["pipeline"]["soil"]["submerged_load_basis"] = "mass_kg_per_m"
    cfg["pipeline"]["system_properties"]["mass"]["water"]["with_internal_fluid"] = 120.0
    model = UpheavalBuckling().get_trench_and_rock_burial_model(cfg, None)["burial_rock_weight"]
    added = model["pipe_seabed"] - model["burial_pipe"]
    assert added * N_PER_M_PER_LBF_PER_IN == pytest.approx(1176.798, rel=1e-12)


@pytest.mark.parametrize("basis", [None, "mass", "kg"])
def test_an_unstated_or_ambiguous_basis_is_refused(basis):
    for cls in (CommonBucklingCaculations, LateralBuckling, UpheavalBuckling):
        with pytest.raises(ValueError, match="submerged_load_basis"):
            cls.get_friction_force(None, _cfg(2.4, basis))
