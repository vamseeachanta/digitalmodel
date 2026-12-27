"""Marine drilling riser stack-ups: cited catalogue, weight hand check, neutral cases (#7293).

The first row is the public OrcaFlex example B01 "Drilling riser" (Orcina),
whose converted copy is held in docs/domains/orcaflex/examples/modular/B01.
Every catalogue number is read back from those files through SOURCE_FIELDS.

Hand check (closed form, not a solver result), main tube per metre:
steel 7850 x pi/4 (0.65^2 - 0.60^2) = 385.33 kg/m (B01 slip joint 0.385 te/m);
mud 2200 x pi/4 x 0.60^2 = 622.04 kg/m; displaced 1025 x pi/4 x 0.65^2 = 340.13 kg/m;
effective 667.24 kg/m.
"""

import math

import pytest

from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.riser_database import drilling_riser_stackups as drs

ROW = "orcina-b01-drilling-riser"


def test_catalogue_loads_with_its_citation():
    rows = drs.load_stackups()
    assert [r["id"] for r in rows] == [ROW]
    assert rows[0]["citation"]["catalogue_number"] == "B01"
    assert rows[0]["status"] == "cited"


@pytest.mark.parametrize("field", sorted(drs.SOURCE_FIELDS))
def test_every_number_equals_the_example_value(field):
    row = drs.stackup_row(ROW)
    assert drs.catalogue_value(row, field) == pytest.approx(drs.source_value(row, field), rel=1e-12)


def test_spot_values():
    row = drs.stackup_row(ROW)
    assert row["water_depth_m"] == 1020.0
    assert row["riser_pipe"]["outer_diameter_m"] == 0.65
    assert row["mud_density_kg_m3"] == pytest.approx(2200.0)
    assert row["tensioners"]["count"] == 4
    assert row["tensioners"]["link_length_tension_m_kn"][-1] == [16.0, 3600.0]


def test_effective_weight_hand_check():
    row = drs.stackup_row(ROW)
    w = drs.effective_mass_per_length(row)
    assert w["main_tube"]["steel_kg_m"] == pytest.approx(7850 * math.pi / 4 * (0.65**2 - 0.6**2))
    assert w["main_tube"]["steel_kg_m"] == pytest.approx(385.33, abs=0.01)
    assert w["main_tube"]["effective_kg_m"] == pytest.approx(667.24, abs=0.01)
    ck = 7850 * math.pi / 4 * (0.1651**2 - 0.1143**2) + 2200 * math.pi / 4 * 0.1143**2 \
        - 1025 * math.pi / 4 * 0.1651**2
    assert w["choke_and_kill_each"]["effective_kg_m"] == pytest.approx(ck)
    assert w["total_effective_kg_m"] == pytest.approx(w["main_tube"]["effective_kg_m"] + 2 * ck)


def test_base_case_spec_is_a_valid_neutral_case():
    case = drs.base_case_spec(ROW)
    validate_case_spec(case)
    assert case["basis"]["status"] == "cited"
    assert case["structure"]["riser_length_m"] == 1020.0
    assert case["environment"]["wave"]["height_m"] == 1.5
    assert "not established" in case["structure"]["buoyancy"]


def test_worked_matrix():
    cases = drs.expand_matrix(ROW, water_depths_m=[500.0, 1020.0, 1500.0],
                              mud_densities_kg_m3=[1030.0, 1500.0, 2200.0],
                              wave_heights_m=[1.5, 6.0])
    assert len(cases) == 18
    assert len({c["case_id"] for c in cases}) == 18
    for case in cases:
        validate_case_spec(case)
    lengths = {c["environment"]["water_depth_m"]: c["structure"]["riser_length_m"] for c in cases}
    assert lengths == {500.0: None, 1020.0: 1020.0, 1500.0: None}


def test_tensioner_tables_and_line_lengths_equal_the_example():
    row = drs.stackup_row(ROW)
    tables = drs.source_tensioners(row)
    assert len(tables) == row["tensioners"]["count"]
    assert all(t == row["tensioners"]["link_length_tension_m_kn"] for t in tables)
    assert drs.source_choke_and_kill_lengths(row) == [row["choke_and_kill"]["length_m"]] * 2


def test_tensioner_table_is_keyed_as_link_length_not_stroke():
    # B01 11_links.yml holds "SpringLength, SpringTension": link length, not stroke.
    row = drs.stackup_row(ROW)
    assert "stroke_tension_m_kn" not in row["tensioners"]
    assert row["tensioners"]["link_length_tension_m_kn"] == drs.source_tensioners(row)[0]
    spec_tensioners = drs.base_case_spec(ROW)["structure"]["tensioners"]
    assert "stroke_tension_m_kn" not in spec_tensioners
    assert spec_tensioners["link_length_tension_m_kn"][0] == [0.0, 2300.0]


def test_a_stream_function_order_on_another_wave_theory_is_refused(tmp_path):
    import json
    import shutil

    from digitalmodel.data_systems.engineering_databases import CatalogueValidationError

    directory = shutil.copytree(drs.DATABASE_DIR, tmp_path / drs.DATABASE)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["source_environment"]["wave_theory"] = "airy"
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="stream function order"):
        drs.load_stackups(directory)


def test_auxiliary_lengths_only_apply_at_the_source_depth():
    cases = drs.expand_matrix(ROW, water_depths_m=[500, 1020, 1500],
                              mud_densities_kg_m3=[2200], wave_heights_m=[1.5])
    assert [c["structure"]["choke_and_kill"]["length_m"] for c in cases] == [None, 1020, None]


@pytest.mark.parametrize("second_length", [0, 9])
def test_tensioner_lengths_increase_strictly(tmp_path, second_length):
    import json
    import shutil

    directory = shutil.copytree(drs.DATABASE_DIR, tmp_path / drs.DATABASE)
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    data["records"][0]["tensioners"]["link_length_tension_m_kn"][1][0] = second_length
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(drs.CatalogueValidationError, match="increasing"):
        drs.load_stackups(directory)


def test_b01_slip_joint_has_finite_axial_stiffness():
    # B01, 05_line_types.yml, Slip Joint EA. At 10% strain EA * strain is 0.1 kN.
    row = drs.stackup_row(ROW)
    types = drs._read_include(drs._source_dir(row), "05_line_types.yml")["LineTypes"]
    ea_kn = next(t["EA"] for t in types if t["Name"] == "Slip Joint")
    assert ea_kn * 0.1 == pytest.approx(0.1)
    note = row["slip_joint"]["axial_stiffness"]
    assert f"EA = {ea_kn:g} kN" in note and "very low axial stiffness" in note
