"""End A flex-joint table written as OrcaFlex variable data (#7290).

The A05 "Lazy wave with FPSO" example (Orcina, OrcaFlex 11.5e; converted copy
in ``docs/domains/orcaflex/examples/modular/A05/``) names the variable-data
table "Flexjoint Stiffness" in its End A ``ConnectionxBendingStiffness`` and
holds the table under ``VariableData: Bendingconnectionstiffness`` as
``IndependentValue, DependentValue`` pairs (deflection angle in deg, restoring
moment). The bridge shall write the same structure in kN.m.
"""

from __future__ import annotations

import pytest
import yaml

from digitalmodel.riser_database.slwr_cases import (
    expand_cases,
    load_slwr_rows,
    to_modular_spec,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import EndConnection

KIP_FT_TO_KN_M = 4448.2216152605 * 0.3048 / 1000.0


@pytest.fixture(scope="module")
def case():
    rows = load_slwr_rows()
    return expand_cases(rows, water_depths_m=[rows[0]["water_depth_m"]],
                        waves=[{"name": "cited", "height_m": 7.62, "period_s": 18.0}],
                        contents=[{"name": "cited", "density_kg_m3": None}])[0]


def test_bridge_writes_the_end_a_table_in_kn_m(case):
    end_a = to_modular_spec(case)["riser"]["lines"][0]["end_a"]
    table = end_a["bending_stiffness_table"]
    assert end_a.get("bending_stiffness", 0) == 0
    assert table["angle_deg"] == case["geometry"]["end_a_bending_stiffness"]["angle_deg"]
    # A05 02_var_data.yml "Flexjoint Stiffness": 20.301771 kip.ft at 1 deg,
    # 140.313621 kip.ft at 15 deg.
    assert table["moment"][table["angle_deg"].index(1.0)] == pytest.approx(
        20.301771 * KIP_FT_TO_KN_M, rel=2e-6)
    assert table["moment"][-1] == pytest.approx(140.313621 * KIP_FT_TO_KN_M, rel=2e-6)
    assert not any("pins End A" in gap for gap in case["sources"]["gaps"])


def test_generated_model_names_the_table_at_end_a(case, tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    spec = ProjectInputSpec.model_validate(to_modular_spec(case))
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    includes = tmp_path / "includes"
    lines = yaml.safe_load((includes / "07_riser_lines.yml").read_text())["Lines"]
    stiffness = lines[0]["ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
                         "ConnectionTwistingStiffness, ConnectionDamping"]
    name = spec.riser.lines[0].end_a.bending_stiffness_table.name
    assert stiffness[0][0] == name
    assert stiffness[1][0] == 0  # End B stays pinned
    var_data = yaml.safe_load((includes / "02_var_data.yml").read_text())["VariableData"]
    table = next(t for t in var_data["Bendingconnectionstiffness"] if t["Name"] == name)
    pairs = table["IndependentValue, DependentValue"]
    assert pairs[0] == [0.0, 0.0]
    assert pairs[-1][0] == 15.0
    assert pairs[-1][1] == pytest.approx(140.313621 * KIP_FT_TO_KN_M, rel=2e-6)
    master = (tmp_path / "master.yml").read_text()
    assert master.index("02_var_data.yml") < master.index("07_riser_lines.yml")


def _end(**table):
    base = {"name": "FJ", "angle_deg": [0.0, 1.0, 2.0], "moment": [0.0, 10.0, 15.0]}
    base.update(table)
    return {"type": "vessel", "name": "Host", "position": [0, 0, 0],
            "bending_stiffness_table": base}


def test_end_connection_accepts_a_table():
    end = EndConnection.model_validate(_end())
    assert end.bending_stiffness_table.moment == [0.0, 10.0, 15.0]


@pytest.mark.parametrize("change", [
    {"angle_deg": [0.0, 1.0]},                  # lengths differ
    {"angle_deg": [0.0, 2.0, 1.0]},             # not increasing
    {"angle_deg": [0.5, 1.0, 2.0]},             # does not start at 0 deg
    {"moment": [1.0, 10.0, 15.0]},              # moment at 0 deg is not 0
    {"moment": [0.0, -1.0, 15.0]},              # negative moment
    {"moment": [0.0, float("nan"), 15.0]},      # not finite
    {"name": ""},
])
def test_bad_table_is_refused(change):
    with pytest.raises(ValueError):
        EndConnection.model_validate(_end(**change))


def test_table_and_linear_stiffness_together_are_refused():
    data = _end()
    data["bending_stiffness"] = 5.0
    with pytest.raises(ValueError, match="bending_stiffness_table"):
        EndConnection.model_validate(data)


def test_table_survives_a_json_round_trip():
    end = EndConnection.model_validate(_end())
    restored = EndConnection.model_validate_json(end.model_dump_json())
    assert restored == end


def test_one_name_for_two_different_tables_is_refused(case, tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    data = to_modular_spec(case)
    line = data["riser"]["lines"][0]
    table = dict(line["end_a"]["bending_stiffness_table"])
    table["moment"] = [2.0 * m for m in table["moment"]]
    line["end_b"]["bending_stiffness_table"] = table
    spec = ProjectInputSpec.model_validate(data)
    with pytest.raises(ValueError, match="two different tables"):
        ModularModelGenerator.from_spec(spec).generate(tmp_path)
