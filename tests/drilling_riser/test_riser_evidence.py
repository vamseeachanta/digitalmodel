"""Hand checks for SI and oilfield inputs, scatter bins and appendix evidence."""

import json
import math

import numpy as np
import pytest

from digitalmodel.drilling_riser import integrity, metocean_inputs as sea
from digitalmodel.drilling_riser import oilfield_weight_buildup as oil
from digitalmodel.drilling_riser.landing_string import bore_stress
from digitalmodel.drilling_riser.model_appendix_lumped import lumped_body_table
from tests.drilling_riser.test_model_appendix_lumped import body
from tests.drilling_riser.test_model_data_appendix import DIGEST, build, component


def test_weight_product():
    w = np.int16(1500)
    assert integrity.riser_effective_tension(2e6, w, np.int16(1500)) == -250000
    assert integrity.minimum_top_tension(w, np.int16(1500), 5e5, 1.2) == 3300000


def test_pressure_end_force():
    # Wall force equals effective tension plus internal minus external end force.
    bore = math.pi / 4 * 0.16**2
    steel = math.pi / 4 * 0.2**2 - bore
    with pytest.raises(ValueError, match="bore_area"):
        integrity.tensile_utilization(4e6, steel, 400e6, internal_pressure=30e6)
    for inside, outside in [(30e6, 0), (30e6, 5e6)]:
        wall = 4e6 + inside * bore - outside * (steel + bore)
        assert integrity.tensile_utilization(
            4e6, steel, 400e6, internal_pressure=inside, external_pressure=outside,
            bore_area=bore) == pytest.approx(wall / (steel * 400e6))


RECORD = dict(wave_height=4.8, wave_period=8)


@pytest.mark.parametrize("edges", [[], [2, math.nan, 6], [2, 2], [3, 2], [0, 1]])
def test_bin_edges(edges):
    with pytest.raises(ValueError, match="hs_bins"):
        sea.reduce_to_scatter([RECORD], hs_bins=edges)
    scatter = sea.reduce_to_scatter([RECORD])
    scatter.tp_bins[:] = edges
    with pytest.raises(ValueError, match="tp_bins"):
        sea.scatter_to_seastates(scatter)


@pytest.mark.parametrize("hs,tp", [(-99, 8), (False, 8), (1, True), (1, 0), (1, -1)])
def test_invalid_observation(hs, tp):
    scatter = sea.reduce_to_scatter([dict(wave_height=hs, wave_period=tp), RECORD])
    assert np.sum(scatter.occurrences) == 1
    assert np.sum(scatter.occurrences[:4]) == 0


def test_bore_pressure_sign():
    stress = bore_stress(0.2, 0.02, 50e6, np.uint32(10000000), 0, 400e6, 0.8)
    assert stress.radial_pa == -10e6
    # Lamé stresses at the bore, principal stresses 50, 45.55556, -10 MPa.
    assert stress.utilisation == pytest.approx(0.180956, abs=1e-6)
    with pytest.raises(ValueError):
        bore_stress(0.2, 0.02, 50e6, np.bool_(False), 0, 400e6, 0.8)


def test_lumped_density():
    sample = body(mass_kg=10000, displaced_volume_m3=8, ca={"x": 1}, drag_area_m2={"x": 5})
    with pytest.raises(ValueError, match="density"):
        lumped_body_table([sample], DIGEST, -1025, 10, 0)
    x = lumped_body_table([sample], DIGEST, 1025, 10, 0)["rows"][0]["directions"]["x"]
    assert x["total_inertial_mass_kg"] == 18200
    assert x["drag_factor_kg_m"] == 3075


@pytest.mark.parametrize("minimum", [-1, math.nan, False])
def test_occurrence_threshold(minimum):
    scatter = sea.reduce_to_scatter([RECORD])
    with pytest.raises((ValueError, TypeError), match="min_occurrence"):
        sea.scatter_to_seastates(scatter, min_occurrence=minimum)


@pytest.mark.parametrize("invalid", ["", {}, [None], None])
def test_damage_records(invalid):
    with pytest.raises(ValueError, match="sea_states"):
        integrity.annual_fatigue_damage(invalid)
    assert integrity.annual_fatigue_damage([]) == 0


def test_mass_warning():
    result = build(component(dry_mass_kg_m=np.float64(100)),
                   component("lower", 5, 0, dry_mass_kg_m=np.float64(200)),
                   limits={"dry_mass_kg_m": 1.5})
    warnings = result["figures"]["C-1"]["flagged_interfaces"]
    assert warnings[0]["metrics"] == ["dry_mass_kg_m"]  # 200/100 > 1.5
    json.dumps(result, allow_nan=False)


def test_unknown_origin():
    lower = component("lower", 5, 0)
    tail = component("tail", 0, -5)
    table = build(component(length_m=0), lower, tail)["tables"]["C.5"]
    assert table["rows"][0]["status"] == "NOT_EVALUATED"
    for row in table["rows"][1:]:
        assert row["segment_count"] == 10
        assert row["node_arc_length_from_line_top_m"] is None
        assert "above" in row["node_position_reason"]
    assert table["line_node_arc_length_from_line_top_m"] is None

    # Restoring the 5 m origin gives 30 half-metre segments, shared ends once.
    valid = build(component(), lower, tail)["tables"]["C.5"]
    assert valid["line_node_arc_length_from_line_top_m"] == [i / 2 for i in range(31)]


def test_flooding_selector():
    with pytest.raises(ValueError, match="flooded"):
        oil.displaced_seawater_weight(21, 19, 1000, flooded="False")
    assert oil.displaced_seawater_weight(21, 19, 1000, flooded=False) == pytest.approx(
        -math.pi / 4 * (21 / 12)**2 * 1000 * 64)


@pytest.mark.parametrize("factor", [-oil.FT3_PER_BBL, 0, math.inf])
def test_barrel_conversion(factor):
    with pytest.raises(ValueError, match="ft3_per_bbl"):
        oil.fluid_column_weight(12, 0, 100, 10, factor)
    assert oil.fluid_column_weight(12, 0, 100, 10) == pytest.approx(math.pi * 25 * 420 / oil.FT3_PER_BBL)


def test_boolean_pressure():
    with pytest.raises(ValueError, match="factor"):
        oil.hydrostatic_head_pressure(10000, oil.SEAWATER_GRADIENT_PSI_FT, False)
    assert oil.hydrostatic_head_pressure(10000, oil.SEAWATER_GRADIENT_PSI_FT) == pytest.approx(
        10000 * 64 / 144)
