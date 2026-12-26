"""Pipe-soil interaction inputs and solver-neutral case matrix (#7322)."""

import json
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.geotechnical.pipe_soil_inputs import (
    PipeSoilInputError,
    load_pipe_soil_inputs,
    pipe_soil_case_matrix,
    write_case_specs,
)

DATA = Path(__file__).resolve().parents[2] / "data" / "pipe_soil"

# API 5L / ASME B36.10M nominal outside diameters: 10-3/4, 12-3/4 and 16 in.
OD_M = (0.27305, 0.32385, 0.4064)
# Illustrative inputs for the worked matrix only, not design values.
WEIGHTS = {"empty": 500.0, "flooded": 1200.0}


def _pipes():
    return [{"id": f"od{round(od * 1000)}", "outer_diameter_m": od,
             "submerged_weight_n_per_m": dict(WEIGHTS)} for od in OD_M]


def test_seabed_values_are_resolved_from_the_geotechnical_database():
    inputs = load_pipe_soil_inputs()
    gom = inputs.seabeds["gom_generic_nc_clay"]
    # S03 Fig. 3: 80 psf at the mudline and 10 psf/ft below it.
    assert gom.values["su_mudline_pa"].value == pytest.approx(3830.42, rel=1e-5)
    assert gom.values["su_gradient_pa_per_m"].value == pytest.approx(1570.87, rel=1e-5)
    assert gom.values["su_mudline_pa"].row_id == "P30"
    assert gom.values["su_mudline_pa"].locator == "Fig. 3"
    onsoy = inputs.seabeds["onsoy_soft_clay"]
    # S01 Sec 4.2 and Eq 9a: 17.5 kN/m3 crust, 15.8 kPa at 2-5 m.
    assert onsoy.values["total_unit_weight_n_per_m3"].value == pytest.approx(17500.0)
    assert onsoy.values["su_pa"].value == pytest.approx(15800.0)
    assert onsoy.values["su_pa"].depth_range == "2-5 m"


def test_qualified_values_are_not_established_and_keep_their_print():
    sand = load_pipe_soil_inputs().seabeds["oysand_sandy_silt"]
    phi = sand.values["critical_state_friction_angle_deg"]
    assert phi.value is None
    assert phi.printed == "about 34 degrees"
    assert "qualified" in phi.reason
    assert "critical_state_friction_angle_deg" in sand.gaps


def test_methods_are_not_established_with_gap_named():
    methods = load_pipe_soil_inputs().methods
    assert {"vertical_embedment", "axial_friction", "lateral_friction",
            "touchdown_stiffness"} <= set(methods)
    assert all(m["status"] == "not established" and m["gap"] for m in methods.values())
    touchdown = methods["touchdown_stiffness"]
    assert "OMAE2009-79259" in touchdown["reference"]
    assert "seabed_nonlinear_soil" in touchdown["reference"]


def test_worked_matrix_case_count_and_traced_soil():
    cases = pipe_soil_case_matrix(_pipes(), load_cases=("empty", "flooded"))
    assert len(cases) == 3 * 3 * 2
    first = cases[0]
    assert first["case_id"] == "od273-gom_generic_nc_clay-empty"
    assert first["geometry"]["outer_diameter_m"] == 0.27305
    assert first["load_case"] == {"name": "empty", "submerged_weight_n_per_m": 500.0}
    su = first["soil"]["values"]["su_mudline_pa"]
    assert su["source_id"] == "S03" and su["row_id"] == "P30"
    assert first["pipe_soil"]["axial_friction"]["status"] == "not established"
    assert first["status"] == "incomplete"
    assert "axial_friction" in first["gaps"]


def test_case_specs_write_as_yaml(tmp_path):
    cases = pipe_soil_case_matrix(_pipes()[:1], seabed_ids=("onsoy_soft_clay",),
                                  load_cases=("flooded",))
    paths = write_case_specs(cases, tmp_path)
    assert [p.name for p in paths] == ["od273-onsoy_soft_clay-flooded.yml"]
    loaded = yaml.safe_load(paths[0].read_text(encoding="utf-8"))
    assert loaded["soil"]["values"]["su_pa"]["value"] == 15800.0


@pytest.mark.parametrize("bad", [
    {"outer_diameter_m": -0.3}, {"outer_diameter_m": math.nan},
    {"submerged_weight_n_per_m": {"flooded": 1200.0}},
])
def test_bad_pipe_inputs_are_refused(bad):
    pipe = {**_pipes()[0], **bad}
    with pytest.raises(PipeSoilInputError):
        pipe_soil_case_matrix([pipe], load_cases=("empty",))


def test_unknown_seabed_is_refused():
    with pytest.raises(PipeSoilInputError):
        pipe_soil_case_matrix(_pipes(), seabed_ids=("nowhere",), load_cases=("empty",))


def test_dataset_rows_name_a_source_that_the_geotechnical_database_holds():
    data = json.loads((DATA / "data.json").read_text(encoding="utf-8"))
    sources = yaml.safe_load((DATA / "sources.yml").read_text(encoding="utf-8"))
    from digitalmodel.geotechnical.database import load_database
    db = load_database()
    for seabed in data["seabeds"]:
        for row_id in seabed["parameters"].values():
            assert db.rows[row_id].source_id in sources["sources"]
