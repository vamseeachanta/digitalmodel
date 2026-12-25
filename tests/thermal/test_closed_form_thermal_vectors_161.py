"""Run the thermal network engine against closed-form resistance and convection vectors (#161).

The vectors in ``tests/fixtures/test_vectors/thermal/closed_form_thermal.yaml`` are the plane-wall,
cylindrical-shell, series, parallel, node-temperature, fin and fin-array relations and the
Dittus-Boelter, Gnielinski and flat-plate correlations (Bergman, Lavine, Incropera and DeWitt, 7th ed.,
chapters 3, 7 and 8), evaluated at chosen inputs with Python ``math`` outside digitalmodel. Each
assertion compares the engine with an outside formula (comparator class: closed-form).
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.thermal import lumped_network as net

FIXTURE = (Path(__file__).resolve().parents[1]
           / "fixtures/test_vectors/thermal/closed_form_thermal.yaml")
DATA = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
VECTORS = {v["id"]: v for v in DATA["worked_examples"]}
FIN_KEYS = ("height", "width", "thickness", "conductivity", "h")


def _close(actual: float, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    assert vector["tolerance_kind"] == "relative"
    ok = math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0)
    assert ok, f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}"


def test_fixture_holds_eleven_traceable_records():
    assert DATA["source_type"] == "literature"
    assert DATA["category"] == "thermal"
    assert len(DATA["worked_examples"]) == 11
    assert len(VECTORS) == 11
    for v in VECTORS.values():
        assert v["use_as_test"] is True
        for field in ("source", "source_version", "source_section", "formula", "inputs",
                      "input_units", "outputs", "output_units", "tolerance", "tolerance_basis"):
            assert v.get(field), f"{v['id']} lacks {field}"
        assert set(v["outputs"]) == set(v["output_units"]), v["id"]
        assert set(v["inputs"]) == set(v["input_units"]), v["id"]


def test_plane_wall_resistance():
    v = VECTORS["plane_wall_1"]
    _close(net.plane_wall_resistance(**v["inputs"]), v, "R")


def test_cylindrical_shell_resistance():
    v = VECTORS["cylinder_shell_1"]
    _close(net.cylinder_resistance(**v["inputs"]), v, "R")


def test_series_and_parallel_resistance():
    v = VECTORS["series_parallel_1"]
    _close(net.series_resistance(*v["inputs"]["series"]), v, "R_series")
    _close(net.parallel_resistance(*v["inputs"]["parallel"]), v, "R_parallel")


def test_composite_wall_node_temperature():
    v = VECTORS["composite_wall_node_1"]
    i = v["inputs"]
    total = net.series_resistance(
        net.plane_wall_resistance(1.0, i["h_inside"], i["area"]),  # 1/(h A) as L/(k A) with L = 1
        net.plane_wall_resistance(i["thickness"], i["conductivity"], i["area"]),
        net.plane_wall_resistance(1.0, i["h_outside"], i["area"]),
    )
    _close(total, v, "R_total")
    _close(net.node_temperature(i["ambient"], i["heat_load"], total), v, "T_node")


def test_fin_efficiency():
    v = VECTORS["fin_efficiency_1"]
    assert v["outputs"]["Bi"] < 0.1  # inside the engine's transverse Biot screen
    _close(net.fin_efficiency(*(v["inputs"][k] for k in FIN_KEYS)), v, "eta")


def test_fin_array_and_bare_base():
    v = VECTORS["fin_array_1"]
    i = v["inputs"]
    fin = [i[k] for k in FIN_KEYS]
    _close(net.fin_array_resistance(i["fin_count"], i["exposed_base_area"], *fin), v, "R")
    _close(net.fin_array_resistance(0, i["exposed_base_area"], *fin), v, "R_no_fins")


@pytest.mark.parametrize("vector_id", ["dittus_boelter_heating_1", "dittus_boelter_cooling_1"])
def test_dittus_boelter(vector_id):
    v = VECTORS[vector_id]
    i = dict(v["inputs"])
    mode = i.pop("fluid_mode")
    result = net.dittus_boelter(**i, fluid_mode=mode)
    _close(result.nusselt, v, "Nu")
    _close(result.h_w_m2k, v, "h")


def test_heating_exponent_exceeds_cooling_for_pr_above_one():
    heat = VECTORS["dittus_boelter_heating_1"]["outputs"]["Nu"]
    cool = VECTORS["dittus_boelter_cooling_1"]["outputs"]["Nu"]
    assert VECTORS["dittus_boelter_heating_1"]["inputs"]["prandtl"] > 1
    assert heat / cool == pytest.approx(4.0 ** 0.1, rel=1e-12)


def test_gnielinski():
    v = VECTORS["gnielinski_1"]
    result = net.gnielinski(**v["inputs"])
    _close(result.nusselt, v, "Nu")
    _close(result.h_w_m2k, v, "h")


def test_flat_plate_laminar():
    v = VECTORS["flat_plate_laminar_1"]
    result = net.flat_plate_laminar(**v["inputs"])
    _close(result.nusselt, v, "Nu")
    _close(result.h_w_m2k, v, "h")


def test_flat_plate_mixed():
    v = VECTORS["flat_plate_mixed_1"]
    result = net.flat_plate_turbulent(**v["inputs"])
    _close(result.nusselt, v, "Nu")
    _close(result.h_w_m2k, v, "h")


def test_correlations_refuse_inputs_outside_their_stated_range():
    duct = dict(VECTORS["gnielinski_1"]["inputs"])
    with pytest.raises(ValueError, match="Re"):
        net.dittus_boelter(**{**duct, "reynolds": 9_000.0}, fluid_mode="heating")
    with pytest.raises(ValueError, match="Re"):
        net.gnielinski(**{**duct, "reynolds": 2_000.0})
    plate = dict(VECTORS["flat_plate_laminar_1"]["inputs"])
    with pytest.raises(ValueError, match="Re"):
        net.flat_plate_laminar(**{**plate, "reynolds": 6e5})
    with pytest.raises(ValueError, match="Re"):
        net.flat_plate_turbulent(**{**plate, "reynolds": 4e5})
