"""Jumper line types carry the A03 Reynolds-number drag table into the spec (#7302).

Comparator: the public OrcaFlex example A03 "Jumper to high tower", converted
copy in docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower/
includes/, read here and not from the catalogue: 02_var_data.yml
``Dragcoefficient`` 'Generic Drag' (Reynolds number against normal Cd, both
dimensionless), 05_line_types.yml ``Cd`` of 'Production Jumper', 'Gas Inject'
and 'Water Inj' (first entry 'Generic Drag', axial 0.008) and
03_environment.yml ``KinematicViscosity`` 1.35e-06 m2/s and
``ReynoldsNumberCalculation`` 'Flow direction'.
"""

from __future__ import annotations

import copy

import numpy as np
import pytest
import yaml

from digitalmodel.riser_database.flexible_jumper_cases import (
    DATABASE_DIR,
    ROOT,
    expand_cases,
    extract_tower,
    load_jumper_rows,
    to_modular_spec,
    to_modular_spec_shared_can,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

A03 = ROOT / "docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower"
JUMPER_TYPES = ("Production Jumper", "Gas Inject", "Water Inj")


def _inc(name):
    return yaml.safe_load((A03 / "includes" / name).read_text(encoding="utf-8"))


def _source_table():
    (table,) = _inc("02_var_data.yml")["VariableData"]["Dragcoefficient"]
    return table["Name"], [[float(r), float(c)] for r, c in table["IndependentValue, DependentValue"]]


@pytest.fixture(scope="module")
def cases():
    rows = load_jumper_rows(DATABASE_DIR)
    return expand_cases(rows, sea_states=[{"name": "source"}], vessel_offsets_m=[0.0])


def _rows(table):
    return [[r, c] for r, c in zip(table["reynolds_number"], table["drag_coefficient"])]


def test_source_jumper_types_name_the_generic_drag_table():
    name, _ = _source_table()
    types = {lt["Name"]: lt for lt in _inc("05_line_types.yml")["LineTypes"]}
    for jumper in JUMPER_TYPES:
        assert types[jumper]["Cd"] == [name, None, 0.008]


@pytest.mark.parametrize("index", range(5))
def test_each_jumper_spec_carries_the_source_table(cases, index):
    _, source = _source_table()
    spec = to_modular_spec(cases[index])
    (line_type,) = spec["riser"]["line_types"]
    (table,) = spec["riser"]["drag_tables"]
    assert line_type["drag_coefficient"] == table["name"] == f"{line_type['description']} drag"
    assert _rows(table) == source
    # First, last and count of the 'Generic Drag' rows (02_var_data.yml).
    assert (_rows(table)[0], _rows(table)[-1], len(source)) == ([1e4, 1.2], [2.5e7, 0.7], 16)
    ProjectInputSpec.model_validate(spec)


def test_row_without_a_table_keeps_the_scalar(cases):
    case = copy.deepcopy(cases[0])
    next(iter(case["materials"]["line_types"].values()))["normal_drag_vs_reynolds"] = None
    spec = to_modular_spec(case)
    assert spec["riser"]["line_types"][0]["drag_coefficient"] == 1.2
    assert spec["riser"]["drag_tables"] == []


def test_two_row_table_on_its_edges_is_accepted(cases):
    case = copy.deepcopy(cases[0])
    props = next(iter(case["materials"]["line_types"].values()))
    # Re built as 0.1 + 0.2 is 0.3 within rounding: equal, so not increasing.
    props["normal_drag_vs_reynolds"] = [[0.3, 1.2], [np.float64(0.1 + 0.2), 0.0]]
    with pytest.raises(ValueError, match="increas"):
        to_modular_spec(case)
    props["normal_drag_vs_reynolds"] = [[np.int32(10000), np.int32(1)], [50000.0, 0.0]]
    (table,) = to_modular_spec(case)["riser"]["drag_tables"]
    assert _rows(table) == [[10000.0, 1.0], [50000.0, 0.0]]
    assert all(type(v) is float for v in table["reynolds_number"] + table["drag_coefficient"])


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), None, True, np.bool_(False),
                                 complex(1, 0), "1.2", np.ma.masked, -0.1])
@pytest.mark.parametrize("column", [0, 1])
def test_bad_table_entry_is_refused(cases, bad, column):
    case = copy.deepcopy(cases[0])
    table = next(iter(case["materials"]["line_types"].values()))["normal_drag_vs_reynolds"]
    table[3][column] = bad
    with pytest.raises((TypeError, ValueError)):
        to_modular_spec(case)


@pytest.mark.parametrize("bad", [[[10000.0, 1.2]], [[10000.0, 1.2], [10000.0, 1.2]],
                                 [[10000.0, 1.2, 0.0], [50000.0, 1.2, 0.0]], "Generic Drag"])
def test_malformed_table_is_refused(cases, bad):
    case = copy.deepcopy(cases[0])
    next(iter(case["materials"]["line_types"].values()))["normal_drag_vs_reynolds"] = bad
    with pytest.raises((TypeError, ValueError)):
        to_modular_spec(case)


def test_shared_can_writes_one_table_per_jumper_line_type(cases):
    _, source = _source_table()
    tower = extract_tower(A03, "Top Can")
    spec = to_modular_spec_shared_can(cases, tower=tower)
    tables = {t["name"]: _rows(t) for t in spec["riser"]["drag_tables"]}
    assert sorted(tables) == sorted(f"{name} drag" for name in JUMPER_TYPES)
    assert all(rows == source for rows in tables.values())
    jumpers = [lt for lt in spec["riser"]["line_types"] if lt["name"].startswith("lt")]
    assert {lt["description"]: lt["drag_coefficient"] for lt in jumpers} == {
        name: f"{name} drag" for name in JUMPER_TYPES}
    ProjectInputSpec.model_validate(spec)


def test_shared_can_refuses_one_line_type_with_two_tables(cases):
    other = copy.deepcopy(cases[3])  # Product N In, also 'Production Jumper'
    other["materials"]["line_types"]["Production Jumper"]["normal_drag_vs_reynolds"][5][1] = 1.0
    with pytest.raises(ValueError, match="Production Jumper"):
        to_modular_spec_shared_can([cases[0], other])


def test_shared_can_refuses_table_names_equal_ignoring_case(cases):
    other = copy.deepcopy(cases[3])  # Product N In
    types = other["materials"]["line_types"]
    types["production jumper"] = types.pop("Production Jumper")
    for section in other["geometry"]["sections"]:
        section["line_type"] = "production jumper"
    with pytest.raises(ValueError, match="ignoring case"):
        to_modular_spec_shared_can([cases[0], other])


def test_generated_model_writes_the_table_and_a03_viscosity(cases, tmp_path):
    _, source = _source_table()
    spec = ProjectInputSpec.model_validate(to_modular_spec(cases[0]))
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    inc = tmp_path / "includes"
    var = yaml.safe_load((inc / "02_var_data.yml").read_text(encoding="utf-8"))["VariableData"]
    (table,) = var["Dragcoefficient"]
    assert table == {"Name": "Production Jumper drag", "IndependentValue, DependentValue": source}
    (line_type,) = yaml.safe_load(
        (inc / "05_riser_line_types.yml").read_text(encoding="utf-8"))["LineTypes"]
    assert line_type["Cd"] == ["Production Jumper drag", None, 0.008]
    env = yaml.safe_load((inc / "03_environment.yml").read_text(encoding="utf-8"))["Environment"]
    source_env = _inc("03_environment.yml")["Environment"]
    assert env["KinematicViscosity"] == source_env["KinematicViscosity"] == 1.35e-06
    assert env["ReynoldsNumberCalculation"] == source_env["ReynoldsNumberCalculation"]


def test_hybrid_tower_writer_carries_the_jumper_tables(tmp_path):
    """The tower writer reuses these line types, so it must write their tables."""
    from digitalmodel.riser_database import hybrid_riser_tower_cases as hrt

    _, source = _source_table()
    case = hrt.expand_cases(hrt.load_tower_rows(), sea_states=[{"name": "source"}],
                            riser_contents_kg_m3=[860.0])[0]
    bridge = {"axial_drag_coefficient": 0.008, "segment_length_m": 10.0,
              "end_bending_stiffness_kn_m_per_rad": 1.0e8,
              "seabed_normal_stiffness_kn_m_m2": 100.0, "seabed_shear_stiffness_kn_m_m2": 100.0}
    data = hrt.to_modular_spec(case, bridge=bridge, jumpers=load_jumper_rows(DATABASE_DIR))
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    inc = tmp_path / "includes"
    var = yaml.safe_load((inc / "02_var_data.yml").read_text(encoding="utf-8"))["VariableData"]
    written = {t["Name"]: t["IndependentValue, DependentValue"] for t in var["Dragcoefficient"]}
    assert written == {f"{name} drag": source for name in JUMPER_TYPES}
    types = yaml.safe_load((inc / "05_riser_line_types.yml").read_text(encoding="utf-8"))
    named = {lt["Cd"][0] for lt in types["LineTypes"] if isinstance(lt["Cd"][0], str)}
    assert named == set(written)
