"""#7295 slice: the flexible jumpers hung from the can in the tower writer.

``hybrid_riser_tower_cases.to_modular_spec(case, bridge=..., jumpers=rows)``
writes the ``data/flexible_jumpers`` rows that hang from the tower can into
the same spec as the can, the support pipe and the risers, so the jumpers'
loads act on the lumped can. The comparators are the catalogue rows, which
committed tests keep equal to the public OrcaFlex example A03 "Jumper to high
tower" (converted copy in ``docs/domains/orcaflex/examples/modular/A03/``),
and the closed-form weight in water of
``flexible_jumper_cases.submerged_weight_n_m``. No OrcaFlex licence is used.
"""

from __future__ import annotations

import copy
import math

import pytest
import yaml

from digitalmodel.riser_database import flexible_jumper_cases as fj
from digitalmodel.riser_database import hybrid_riser_tower_cases as hrt
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

BRIDGE = {
    "axial_drag_coefficient": 0.008, "segment_length_m": 10.0,
    "end_bending_stiffness_kn_m_per_rad": 1.0e8,
    "seabed_normal_stiffness_kn_m_m2": 100.0, "seabed_shear_stiffness_kn_m_m2": 100.0,
}
TOWER_LINES = ["Tower", "Product Riser1", "Product Riser2", "Product Riser3", "Product Riser4"]


@pytest.fixture(scope="module")
def case():
    rows = hrt.load_tower_rows()
    return hrt.expand_cases(rows, sea_states=[{"name": "source"}],
                            riser_contents_kg_m3=[860.0])[0]


@pytest.fixture(scope="module")
def jumpers():
    return fj.load_jumper_rows()


def test_spec_with_jumpers_builds_and_writes_every_line(case, jumpers, tmp_path):
    data = hrt.to_modular_spec(case, bridge=BRIDGE, jumpers=jumpers)
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    lines = yaml.safe_load((tmp_path / "includes" / "07_riser_lines.yml")
                           .read_text(encoding="utf-8"))["Lines"]
    assert [line["Name"] for line in lines] == [
        "Product N Out", "Gas", "Water", "Product N In", "Product S In", *TOWER_LINES]


def test_jumpers_run_from_their_cited_host_to_the_can(case, jumpers):
    data = hrt.to_modular_spec(case, bridge=BRIDGE, jumpers=jumpers)
    vessel = data["riser"]["vessel"]
    # A03: FPSO at (93, -5, -2) m, heading 90 deg; held with no motion.
    assert vessel["name"] == "FPSO"
    assert vessel["position"] == [93.0, -5.0, -2.0]
    assert vessel["orientation"] == [0, 0, 90.0]
    assert vessel["primary_motion"] == "None" and vessel["included_in_statics"] == "None"
    lines = {line["name"]: line for line in data["riser"]["lines"]}
    for row in jumpers:
        line = lines[row["line_name"]]
        assert line["end_a"]["type"] == "vessel" and line["end_a"]["name"] == "FPSO"
        assert line["end_a"]["position"] == row["end_a"]["position_on_host_m"]
        assert line["end_b"]["type"] == "buoy" and line["end_b"]["name"] == "Top Can"
        assert line["end_b"]["position"] == row["end_b"]["position_on_buoy_m"]
        assert (line["end_b"]["azimuth"], line["end_b"]["declination"]) == (0.0, 30.0)
        assert [s["length"] for s in line["sections"]] == [s["length_m"] for s in row["sections"]]


def test_jumper_weight_in_water_matches_the_hand_check(case, jumpers):
    data = hrt.to_modular_spec(case, bridge=BRIDGE, jumpers=jumpers)
    types = {lt["name"]: lt for lt in data["riser"]["line_types"]}
    rho = case["environment"]["water_density_kg_m3"]
    lines = {line["name"]: line for line in data["riser"]["lines"]}
    for row in jumpers:
        line = lines[row["line_name"]]
        lt = types[line["sections"][0]["line_type"]]
        assert lt["description"] == row["sections"][0]["line_type"]
        od, id_ = lt["outer_diameter"], lt["inner_diameter"]
        written = (lt["mass_per_length"] * 1000 + line["contents"]["density"] * 1000
                   * math.pi / 4 * id_**2 - rho * math.pi / 4 * od**2) * hrt.STANDARD_GRAVITY
        assert written == pytest.approx(fj.submerged_weight_n_m(row), rel=1e-12)


def test_tower_lines_and_can_are_unchanged_by_the_jumpers(case, jumpers):
    plain = hrt.to_modular_spec(case, bridge=BRIDGE)
    data = hrt.to_modular_spec(case, bridge=BRIDGE, jumpers=jumpers)
    assert data["riser"]["buoys"] == plain["riser"]["buoys"]
    assert data["environment"] == plain["environment"]
    assert data["riser"]["lines"][len(jumpers):] == plain["riser"]["lines"]
    tower_types = {lt["name"] for lt in plain["riser"]["line_types"]}
    assert [lt for lt in data["riser"]["line_types"] if lt["name"] in tower_types] == (
        plain["riser"]["line_types"])


def _changed(jumpers, index, path, value):
    rows = copy.deepcopy(jumpers)
    target = rows[index]
    for key in path[:-1]:
        target = target[key]
    target[path[-1]] = value
    return rows


@pytest.mark.parametrize("path, value, match", [
    (("end_b", "buoy_name"), "Other Can", "does not hang from"),
    (("end_b", "buoy_initial_position_m"), [0.0, 0.0, -61.0], "does not hang from"),
    (("source_dir",), "docs/elsewhere", "does not hang from"),
    (("end_a", "host_name"), "Other FPSO", "host"),
    (("end_a", "host_heading_deg"), 0.0, "host"),
    (("water_depth_m",), 1000.0, "water depth"),
    (("line_name",), "Gas", "once"),
    (("line_name",), "Tower", "once"),
])
def test_jumpers_off_this_can_host_or_water_are_refused(case, jumpers, path, value, match):
    with pytest.raises(ValueError, match=match):
        hrt.to_modular_spec(case, bridge=BRIDGE, jumpers=_changed(jumpers, 2, path, value))


def test_an_empty_jumper_list_is_refused(case):
    with pytest.raises(ValueError, match="no jumper"):
        hrt.to_modular_spec(case, bridge=BRIDGE, jumpers=[])


def test_tower_name_is_preserved_independently_of_jumper_names(jumpers):
    row = hrt.load_tower_rows()[0]
    row["can_name"] = "Other Can"
    case = hrt.expand_cases([row], sea_states=[{"name": "source"}],
                            riser_contents_kg_m3=[860.0])[0]
    with pytest.raises(ValueError, match="Other Can"):
        hrt.to_modular_spec(case, bridge=BRIDGE, jumpers=jumpers)
    riser = hrt.to_modular_spec(case, bridge=BRIDGE)["riser"]
    assert riser["buoys"][0]["name"] == "Other Can"
    assert all(line["end_a"]["name"] == "Other Can" for line in riser["lines"])


def test_bridge_gaps_name_the_jumper_basis():
    gaps = " ".join(hrt.MODULAR_BRIDGE_GAPS)
    for word in ("``jumpers``", "no motion", "environment", "Control N", "Product N In",
                 "Product S In", "Control S", "Product S Out"):
        assert word in gaps
