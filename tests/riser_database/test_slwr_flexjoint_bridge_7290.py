"""End A flex-joint table written as OrcaFlex variable data (#7290).

The A05 "Lazy wave with FPSO" example (Orcina, OrcaFlex 11.5e; converted copy
in ``docs/domains/orcaflex/examples/modular/A05/``) names the variable-data
table "Flexjoint Stiffness" in its End A ``ConnectionxBendingStiffness`` and
holds the table under ``VariableData: Bendingconnectionstiffness`` as
``IndependentValue, DependentValue`` pairs (deflection angle in deg, restoring
moment). The bridge shall write the same structure in kN.m.
"""

from __future__ import annotations

import copy
from datetime import datetime

import numpy as np
import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.riser_database.slwr_cases import (
    expand_cases,
    load_slwr_rows,
    to_modular_spec,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import EndStiffnessTable

KIP_FT_TO_KN_M = 4448.2216152605 * 0.3048 / 1000.0


@pytest.fixture(scope="module")
def case():
    rows = load_slwr_rows()
    return expand_cases(rows, water_depths_m=[rows[0]["water_depth_m"]],
                        waves=[{"name": "cited", "height_m": 7.62, "period_s": 18.0}],
                        contents=[{"name": "cited", "density_kg_m3": None}])[0]


def test_bridge_writes_the_end_a_table_in_kn_m(case):
    end_a = to_modular_spec(case)["riser"]["lines"][0]["end_a"]
    (table,) = to_modular_spec(case)["riser"]["end_stiffness_tables"]
    assert end_a["bending_stiffness_table"] == table["name"] == "Flexjoint Stiffness"
    assert end_a.get("bending_stiffness", 0) == 0
    assert table["angle"] == case["geometry"]["end_a_bending_stiffness"]["angle_deg"]
    # A05 02_var_data.yml "Flexjoint Stiffness": 20.301771 kip.ft at 1 deg,
    # 140.313621 kip.ft at 15 deg.
    assert table["moment"][table["angle"].index(1.0)] == pytest.approx(
        20.301771 * KIP_FT_TO_KN_M, rel=2e-6)
    assert table["moment"][-1] == pytest.approx(140.313621 * KIP_FT_TO_KN_M, rel=2e-6)
    assert not any("pins End A" in gap for gap in case["sources"]["gaps"])


def test_generated_model_names_the_table_at_end_a(case, tmp_path):
    spec = ProjectInputSpec.model_validate(to_modular_spec(case))
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    includes = tmp_path / "includes"
    lines = yaml.safe_load((includes / "07_riser_lines.yml").read_text())["Lines"]
    stiffness = lines[0]["ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
                         "ConnectionTwistingStiffness, ConnectionDamping"]
    name = spec.riser.lines[0].end_a.bending_stiffness_table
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


def _table(**change):
    return {"name": "FJ", "angle": [0.0, 1.0, 2.0], "moment": [0.0, 10.0, 15.0], **change}


def test_table_survives_a_json_round_trip():
    table = EndStiffnessTable.model_validate(_table())
    assert table.moment == [0.0, 10.0, 15.0]
    assert EndStiffnessTable.model_validate_json(table.model_dump_json()) == table


@pytest.mark.parametrize("change", [
    {"angle": [0.0, 1.0]},                  # lengths differ
    {"angle": [0.0, 2.0, 1.0]},             # not increasing
    {"angle": [0.5, 1.0, 2.0]},             # does not start at 0 deg
    {"moment": [1.0, 10.0, 15.0]},          # moment at 0 deg is not 0
    {"moment": [0.0, -1.0, 15.0]},          # negative moment
    {"moment": 15.0},                       # not a list
    {"name": ""},
])
def test_bad_table_is_refused(change):
    with pytest.raises(ValidationError):
        EndStiffnessTable.model_validate(_table(**change))


@pytest.mark.parametrize("field", ["angle", "moment"])
@pytest.mark.parametrize("bad", [
    True, np.True_, float("nan"), float("inf"), None, "1.0", "abc", 1 + 0j, np.ma.masked,
    datetime(2026, 1, 1), np.timedelta64(1, "s"),
], ids=repr)
def test_non_real_entry_is_refused(field, bad):
    with pytest.raises(ValidationError):
        EndStiffnessTable.model_validate(_table(**{field: [0.0, bad, 15.0]}))


def test_bridge_refuses_a_boolean_moment(case):
    data = copy.deepcopy(case)
    data["geometry"]["end_a_bending_stiffness"]["moment_n_m"][1] = True
    with pytest.raises(TypeError, match="moment_n_m"):
        to_modular_spec(data)


def test_one_name_for_two_tables_is_refused(case):
    data = to_modular_spec(case)
    (table,) = data["riser"]["end_stiffness_tables"]
    data["riser"]["end_stiffness_tables"].append(
        {**table, "moment": [2.0 * m for m in table["moment"]]})
    with pytest.raises(ValidationError, match="unique"):
        ProjectInputSpec.model_validate(data)
