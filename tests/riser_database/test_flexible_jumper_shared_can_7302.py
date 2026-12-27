"""Five uniform-content A03 jumpers on the one tower can in one spec (#7302).

The original catalogue held three of the eight A03 jumpers; Product N In and
Product S In are now added. Control N, Control S and Product S Out are absent.

Source: the public OrcaFlex example A03 "Jumper to high tower", converted copy
in docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower/
includes/07_lines.yml, OrcaFlex 11.6b. Each connection is in its parent's axes.
"""

from __future__ import annotations

import copy
import math

import pytest
import yaml

from digitalmodel.riser_database.flexible_jumper_cases import (
    DATABASE_DIR,
    ROOT,
    expand_cases,
    extract_tower,
    load_jumper_rows,
    to_modular_spec_shared_can,
)

A03 = ROOT / "docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower"


@pytest.fixture(scope="module")
def tower():
    return extract_tower(A03, "Top Can")


@pytest.fixture(scope="module")
def cases():
    rows = load_jumper_rows(DATABASE_DIR)
    return expand_cases(rows, sea_states=[{"name": "source"}], vessel_offsets_m=[0.0])


def _spec(cases, tower=None):
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    return ProjectInputSpec.model_validate(to_modular_spec_shared_can(cases, tower=tower))


def test_five_jumpers_end_on_the_can_at_their_source_connections(cases, tower):
    spec = _spec(cases, tower)
    (buoy,) = spec.riser.buoys
    assert buoy.name == "Top Can"
    names = [line.name for line in spec.riser.lines]
    assert names == ["Product N Out", "Gas", "Water", "Product N In", "Product S In",
                     "Tower", "Product Riser1", "Product Riser2", "Product Riser3", "Product Riser4"]
    ends = {line.name: line for line in spec.riser.lines[:5]}
    a_x = {"Product N Out": 21.5, "Gas": 6.5, "Water": 3.5, "Product N In": 9.5, "Product S In": 0.5}
    b_y = {"Product N Out": 2.80031261898868, "Gas": 0.400312618988682,
           "Water": -0.399687381011318, "Product N In": 1.20031261898868,
           "Product S In": -1.19968738101132}
    for name, line in ends.items():
        assert line.end_a.type.value == "vessel" and line.end_a.name == "FPSO"
        assert line.end_a.position == pytest.approx([a_x[name], -10.5, -6.0])
        assert line.end_b.type.value == "buoy" and line.end_b.name == "Top Can"
        assert line.end_b.position == pytest.approx([-5.0, b_y[name], 20.4997919678959])


def test_each_jumper_keeps_its_own_line_type(cases, tower):
    spec = _spec(cases, tower)
    by_name = {t.name: t.description for t in spec.riser.line_types}
    descriptions = list(by_name.values())
    for wanted in ("Production Jumper", "Gas Inject", "Water Inj", "Support"):
        assert descriptions.count(wanted) == 1
    sections = {line.name: by_name[line.sections[0].line_type]
                for line in spec.riser.lines[:5]}
    assert sections == {"Product N Out": "Production Jumper", "Gas": "Gas Inject",
                        "Water": "Water Inj", "Product N In": "Production Jumper",
                        "Product S In": "Production Jumper"}
    assert len(by_name) == len(spec.riser.line_types)


def test_without_tower_each_end_b_is_fixed_at_its_global_position(cases):
    spec = _spec(cases)
    assert spec.riser.buoys == []
    assert [line.end_b.type.value for line in spec.riser.lines] == ["fixed"] * 5
    # Can initial position (288.819479118465, 0.0159878659499251, -61.262885511286)
    # plus each connection, level start.
    ys = sorted(line.end_b.position[1] for line in spec.riser.lines)
    assert ys == pytest.approx([0.0159878659499251 - 1.19968738101132,
                                0.0159878659499251 - 0.399687381011318,
                                0.0159878659499251 + 0.400312618988682,
                                0.0159878659499251 + 1.20031261898868,
                                0.0159878659499251 + 2.80031261898868])


def test_refuses_cases_that_differ_in_environment_or_host(cases, tower):
    other = copy.deepcopy(cases)
    other[1]["load_case"]["vessel_offset_m"] = 10.0
    other[1]["geometry"]["end_a"]["host_position_m"][0] += 10.0
    with pytest.raises(ValueError, match="host"):
        to_modular_spec_shared_can(other, tower=tower)
    other = copy.deepcopy(cases)
    other[2]["environment"]["wave_trains"][0]["height_m"] += 1.0
    with pytest.raises(ValueError, match="environment"):
        to_modular_spec_shared_can(other, tower=tower)


def test_refuses_duplicate_jumpers_and_an_empty_list(cases, tower):
    with pytest.raises(ValueError, match="Gas"):
        to_modular_spec_shared_can([cases[0], cases[1], cases[1]], tower=tower)
    with pytest.raises(ValueError, match="empty"):
        to_modular_spec_shared_can([], tower=tower)


def test_refuses_a_jumper_name_differing_only_in_case(cases, tower):
    recased = copy.deepcopy(cases[1])
    recased["sources"]["line_name"] = recased["sources"]["line_name"].swapcase()
    with pytest.raises(ValueError, match="duplicate jumper"):
        to_modular_spec_shared_can([cases[0], cases[1], recased], tower=tower)


@pytest.mark.parametrize("bad", [None, "", 7, True])
def test_refuses_a_jumper_name_that_is_not_text(cases, tower, bad):
    other = copy.deepcopy(cases)
    other[1]["sources"]["line_name"] = bad
    with pytest.raises(TypeError, match="line names"):
        to_modular_spec_shared_can(other, tower=tower)


def test_refuses_a_line_type_name_with_two_property_sets(cases, tower):
    other = copy.deepcopy(cases)
    props = other[1]["materials"]["line_types"].pop("Gas Inject")
    props["outer_diameter_m"] *= 2.0
    other[1]["materials"]["line_types"]["Production Jumper"] = props
    for section in other[1]["geometry"]["sections"]:
        section["line_type"] = "Production Jumper"
    with pytest.raises(ValueError, match="Production Jumper"):
        to_modular_spec_shared_can(other, tower=tower)


def test_generated_model_has_five_jumpers_on_the_can(cases, tower, tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator

    out = tmp_path / "shared_can"
    ModularModelGenerator.from_spec(_spec(cases, tower)).generate(out)
    docs = [yaml.safe_load(p.read_text()) for p in (out / "includes").glob("*.yml")]
    lines = next(d["Lines"] for d in docs if isinstance(d, dict) and "Lines" in d)
    conn = {line["Name"]: next(v for k, v in line.items() if k.startswith("Connection, "))
            for line in lines}
    assert len(lines) == len(conn) == 10
    for name in ("Product N Out", "Gas", "Water", "Product N In", "Product S In"):
        assert conn[name][0][0] == "FPSO"
        assert conn[name][1][0] == "Top Can"
    assert sum(1 for c in conn.values() if c[0][0] == "Top Can") == 5
    assert all(math.isfinite(float(c[1][1])) for c in conn.values())


def test_shared_can_scope_matches_a03_source(cases, tower):
    lines = yaml.safe_load((A03 / "includes/07_lines.yml").read_text())["Lines"]
    source = {line["Name"] for line in lines for key, ends in line.items()
              if key.startswith("Connection, ") and [end[0] for end in ends] == ["FPSO", "Top Can"]}
    original = [c for c in cases if c["sources"]["line_name"] in {"Product N Out", "Gas", "Water"}]
    included = {line.name for line in _spec(original, tower).riser.lines if line.end_a.name == "FPSO"}
    assert len(source) == 8
    assert source - included == {"Control N", "Product N In", "Product S In",
                                 "Control S", "Product S Out"}
    assert "three of eight" in to_modular_spec_shared_can.__doc__
