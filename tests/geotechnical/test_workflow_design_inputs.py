"""Capacity and load magnitudes at the workflow boundary."""
import pytest

from digitalmodel.geotechnical.workflow import GeotechnicalWorkflow


def run_design(tmp_path, calculation, design, **changes):
    params = {
        "pile_axial_capacity": dict(
            pile=dict(diameter_m=1, embedded_length_m=10, tip_condition="closed"),
            soil=dict(Su_kpa=50, sigma_v_kpa=50)),
        "drag_anchor": dict(anchor=dict(weight_kn=120, soil_type="soft_clay",
                                        anchor_type="stevpris_mk3")),
        "suction_anchor": dict(caisson=dict(diameter_m=4, length_m=8), soil=dict(Su_kpa=20)),
    }[calculation]
    params.update(changes, design=design)
    config = {"_config_dir_path": tmp_path,
              "geotechnical": {"calculation": calculation, calculation: params}}
    return GeotechnicalWorkflow().router(config)["geotechnical"][calculation]["design"]


def test_layer_total_matches_specified_embedment(tmp_path):
    layer = dict(thickness_m=10, Su_kpa=50, sigma_v_kpa=50)
    design = dict(applied_load_kn=800)
    result = run_design(tmp_path, "pile_axial_capacity", design, soil_layers=[layer])
    # Shaft + closed tip, (pi*10*25 + 9*50*pi/4)/2 kN.
    assert result["allowable_capacity_kn"] == pytest.approx(569.41, abs=0.01)
    assert result["status"] == "FAIL"
    layer["thickness_m"] = 20
    with pytest.raises(ValueError, match="embedded_length_m"):
        run_design(tmp_path, "pile_axial_capacity", design, soil_layers=[layer])


@pytest.mark.parametrize("calculation,field", [
    ("pile_axial_capacity", "applied_load_kn"), ("drag_anchor", "required_holding_kn"),
])
def test_negative_demand(tmp_path, calculation, field):
    with pytest.raises(ValueError, match=field):
        run_design(tmp_path, calculation, {field: -800})


@pytest.mark.parametrize("calculation", ["pile_axial_capacity", "drag_anchor", "suction_anchor"])
@pytest.mark.parametrize("factor", [True, 0, float("nan")])
def test_invalid_safety_factor(tmp_path, calculation, factor):
    with pytest.raises((TypeError, ValueError), match="factor_of_safety"):
        run_design(tmp_path, calculation, dict(factor_of_safety=factor))


def test_boolean_anchor_weight(tmp_path):
    anchor = dict(weight_kn=True, soil_type="soft_clay", anchor_type="stevpris_mk3")
    with pytest.raises(ValueError, match="weight"):
        run_design(tmp_path, "drag_anchor", dict(required_holding_kn=10), anchor=anchor)
