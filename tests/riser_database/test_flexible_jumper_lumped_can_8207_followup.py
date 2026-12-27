"""After-merge read of #8207: can stack order, tower torsion, tower drag inputs.

Sources:
- Orcina, OrcaFlex help, "6D buoys: Spar buoy and towed fish properties":
  "The cylinders are numbered backwards along their axis", so cylinder 1 is
  at the top of the stack and the last cylinder sits on the stack base.
- Public OrcaFlex example A03 "Jumper to high tower", converted copy in
  docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower/
  includes/07_lines.yml: the five tower lines ('Tower', 'Product Riser1' to
  'Product Riser4') have ``IncludeTorsion: Yes`` and twisting stiffness
  Infinity at both ends; the eight jumpers have ``IncludeTorsion: No``.
- 02_var_data.yml 'Generic Drag', the tower lines' normal drag table.

Hand check for point 1 (five cylinders, length 8 m, base at z = -20 m, so the
centres from the top are +16, +8, 0, -8, -16 m). With cylinder 1 at OD 20 m
its volume is 4 v against v for each 10 m cylinder:
(4 x 16 + 8 + 0 - 8 - 16) / 8 = 48 / 8 = +6 m. With the last cylinder at OD
20 m: (16 + 8 + 0 - 8 - 4 x 16) / 8 = -48 / 8 = -6 m. The middle one: 0 m.
"""

from __future__ import annotations

import copy
import datetime
import math
import shutil

import numpy as np
import pytest
import yaml

from digitalmodel.riser_database.flexible_jumper_cases import (
    DATABASE_DIR,
    ROOT,
    expand_cases,
    extract_tower,
    load_jumper_rows,
    lumped_can_equivalent,
    to_modular_spec,
)

A03 = ROOT / "docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower"
TOWER_LINES = ["Tower", "Product Riser1", "Product Riser2", "Product Riser3",
               "Product Riser4"]
BAD = [True, np.True_, np.ma.masked, math.nan, None, np.timedelta64(8, "s"),
       datetime.timedelta(seconds=8), datetime.datetime(2026, 1, 1), 8 + 0j, "8 m"]


@pytest.fixture(scope="module")
def tower():
    return extract_tower(A03, "Top Can")


@pytest.fixture(scope="module")
def case():
    rows = load_jumper_rows(DATABASE_DIR)
    return expand_cases(rows, sea_states=[{"name": "source"}], vessel_offsets_m=[0.0])[0]


# Point 1: cylinder 1 is at the top of the stack.

@pytest.mark.parametrize("index, expected", [(0, 6.0), (2, 0.0), (4, -6.0)])
def test_centre_of_volume_counts_cylinder_one_at_the_top(tower, index, expected):
    t = copy.deepcopy(tower)
    t["can"]["cylinders"][index]["outer_diameter_m"] = 20.0
    assert lumped_can_equivalent(t)["centre_of_volume_m"][2] == pytest.approx(expected)


def test_unequal_lengths_keep_each_volume_with_its_cylinder(tower):
    # Lengths from the top 4, 8, 8, 8, 12 m (40 m, base -20 m): from the base
    # the spans are [-20, -8], [-8, 0], [0, 8], [8, 16], [16, 20], so the
    # centres from the top are 18, 12, 4, -4, -14 m. With cylinder 1 at OD
    # 20 m (4 x 100 / 100 = 4 times the area) the volumes are 16, 8, 8, 8 and
    # 12 area-metres of OD 10 m: (16 x 18 + 8 x 12 + 8 x 4 - 8 x 4 - 12 x 14)
    # / 52 = (288 + 96 + 32 - 32 - 168) / 52 = 216 / 52 = 4.153846 m.
    t = copy.deepcopy(tower)
    for cyl, length in zip(t["can"]["cylinders"], [4.0, 8.0, 8.0, 8.0, 12.0]):
        cyl["length_m"] = length
    t["can"]["cylinders"][0]["outer_diameter_m"] = 20.0
    assert lumped_can_equivalent(t)["centre_of_volume_m"][2] == pytest.approx(216 / 52)


def test_lumped_can_accepts_numpy_integers(tower):
    t = copy.deepcopy(tower)
    for cyl in t["can"]["cylinders"]:
        cyl["length_m"] = np.int64(8)
        cyl["outer_diameter_m"] = np.int32(10)
    lumped = lumped_can_equivalent(t)
    assert lumped["volume_m3"] == pytest.approx(5 * math.pi / 4 * 100 * 8)
    assert lumped["centre_of_volume_m"][2] == pytest.approx(0.0)


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("field", ["outer_diameter_m", "length_m"])
def test_lumped_can_refuses_a_bad_cylinder_size(tower, field, bad):
    t = copy.deepcopy(tower)
    t["can"]["cylinders"][1][field] = bad
    with pytest.raises((TypeError, ValueError)):
        lumped_can_equivalent(t)


@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_lumped_can_refuses_a_bad_coefficient_or_mass(tower, bad):
    for edit in (lambda c: c["cylinders"][0]["drag_coefficient"].__setitem__("axial", bad),
                 lambda c: c["cylinders"][0]["added_mass_coefficient"].__setitem__("normal", bad),
                 lambda c: c["cylinders"][0]["drag_area_m2"].__setitem__("normal", bad),
                 lambda c: c.__setitem__("mass_kg", bad),
                 lambda c: c["stack_base_centre_m"].__setitem__(2, bad)):
        t = copy.deepcopy(tower)
        edit(t["can"])
        with pytest.raises((TypeError, ValueError)):
            lumped_can_equivalent(t)


# Point 2: the tower lines keep their torsion and twisting stiffness.

def _generated_lines(case, tower, tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    out = tmp_path / "jumper_tower"
    spec = ProjectInputSpec.model_validate(to_modular_spec(case, tower=tower))
    ModularModelGenerator.from_spec(spec).generate(out)
    docs = [yaml.safe_load(p.read_text()) for p in (out / "includes").glob("*.yml")]
    lines = next(d["Lines"] for d in docs if isinstance(d, dict) and "Lines" in d)
    return {line["Name"]: line for line in lines}


def test_tower_lines_keep_source_torsion(case, tower, tmp_path):
    source = {line["Name"]: line for line in yaml.safe_load(
        (A03 / "includes/07_lines.yml").read_text(encoding="utf-8"))["Lines"]}
    lines = _generated_lines(case, tower, tmp_path)
    stiff_key = ("ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
                 "ConnectionTwistingStiffness, ConnectionDamping")
    for name in TOWER_LINES:
        assert source[name]["IncludeTorsion"] is True
        assert lines[name]["IncludeTorsion"] == "Yes", name
        assert [row[2] for row in lines[name][stiff_key]] == ["Infinity", "Infinity"], name
    assert lines["Flexible jumper"]["IncludeTorsion"] == "No"
    assert [row[2] for row in lines["Flexible jumper"][stiff_key]] == [None, None]


def test_extracted_tower_lines_carry_torsion(tower):
    for line in tower["lines"]:
        assert line["include_torsion"] is True
        assert math.isinf(line["end_a"]["twisting_stiffness"])
        assert math.isinf(line["end_b"]["twisting_stiffness"])


@pytest.mark.parametrize("bad", BAD + [-1.0], ids=repr)
def test_spec_refuses_a_bad_twisting_stiffness(case, tower, bad):
    t = copy.deepcopy(tower)
    t["lines"][0]["end_b"]["twisting_stiffness"] = bad
    if bad is None:  # None is the stated "not given" value; torsion on needs one.
        with pytest.raises(ValueError, match="twisting"):
            to_modular_spec(case, tower=t)
        return
    with pytest.raises((TypeError, ValueError)):
        to_modular_spec(case, tower=t)


@pytest.mark.parametrize("bad", [1, np.True_, None, "Yes"], ids=repr)
def test_spec_refuses_a_non_boolean_torsion_flag(case, tower, bad):
    t = copy.deepcopy(tower)
    t["lines"][0]["include_torsion"] = bad
    with pytest.raises(TypeError, match="include_torsion"):
        to_modular_spec(case, tower=t)


# Point 3: the tower drag table and scalar coefficients are validated.

def _a03_copy(tmp_path, edit):
    target = tmp_path / "A03"
    shutil.copytree(A03, target)
    edit(target / "includes")
    return target


def _set_var_data(includes, value, index=0):
    path = includes / "02_var_data.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    (table,) = [t for t in data["VariableData"]["Dragcoefficient"] if t["Name"] == "Generic Drag"]
    table["IndependentValue, DependentValue"][index][1] = value
    path.write_text(yaml.safe_dump(data), encoding="utf-8")


def test_extract_tower_refuses_nan_in_the_drag_table(tmp_path):
    source = _a03_copy(tmp_path, lambda inc: _set_var_data(inc, math.nan))
    with pytest.raises(ValueError, match="drag"):
        extract_tower(source, "Top Can")


def test_extract_tower_refuses_nan_later_in_the_drag_table(tmp_path):
    source = _a03_copy(tmp_path, lambda inc: _set_var_data(inc, math.nan, index=3))
    with pytest.raises(ValueError, match="drag"):
        extract_tower(source, "Top Can")


@pytest.mark.parametrize("key", ["Cdz", "Can", "SeabedLateralFrictionCoefficient"])
def test_extract_tower_refuses_a_nan_scalar_coefficient(tmp_path, key):
    def edit(includes):
        path = includes / "05_line_types.yml"
        data = yaml.safe_load(path.read_text(encoding="utf-8"))
        support = next(lt for lt in data["LineTypes"] if lt["Name"] == "Support")
        support[key] = math.nan
        path.write_text(yaml.safe_dump(data), encoding="utf-8")

    with pytest.raises(ValueError):
        extract_tower(_a03_copy(tmp_path, edit), "Top Can")


@pytest.mark.parametrize("bad", BAD + [-0.1], ids=repr)
@pytest.mark.parametrize("field", ["normal_drag_coefficient", "axial_drag_coefficient",
                                   "normal_added_mass_coefficient", "poisson_ratio"])
def test_spec_refuses_a_bad_tower_coefficient(case, tower, field, bad):
    t = copy.deepcopy(tower)
    t["lines"][0][field] = bad
    with pytest.raises((TypeError, ValueError)):
        to_modular_spec(case, tower=t)


def test_spec_writes_no_nan_drag(case, tower, tmp_path):
    lines = _generated_lines(case, tower, tmp_path)
    assert lines  # generated
    text = "".join(p.read_text() for p in (tmp_path / "jumper_tower" / "includes").glob("*.yml"))
    assert ".nan" not in text


# Fix round 2, point 1: the twisting column is kN.m/degree in OrcaFlex.
# Hand arithmetic: 10 kN.m/deg x 180/pi = 572.9577951 kN.m/rad;
# 12.5 kN.m/rad x pi/180 = 0.2181661565 kN.m/deg.

def _set_tower_twist(includes, value, gamma=None):
    path = includes / "07_lines.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    (line,) = [item for item in data["Lines"] if item["Name"] == "Tower"]
    key = next(k for k in line if k.startswith("ConnectionxBendingStiffness"))
    for row in line[key]:
        row[2] = value
    if gamma is not None:
        line[next(k for k in line if k.startswith("Connection,"))][1][6] = gamma
    path.write_text(yaml.safe_dump(data), encoding="utf-8")


def test_finite_source_twist_reads_per_degree_and_writes_back(case, tmp_path):
    source = _a03_copy(tmp_path, lambda inc: _set_tower_twist(inc, 10))
    t = extract_tower(source, "Top Can")
    (line,) = [item for item in t["lines"] if item["name"] == "Tower"]
    for key in ("end_a", "end_b"):
        assert line[key]["twisting_stiffness"] == pytest.approx(572.9577951, rel=1e-9)
    lines = _generated_lines(case, t, tmp_path)
    stiff_key = ("ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
                 "ConnectionTwistingStiffness, ConnectionDamping")
    assert [row[2] for row in lines["Tower"][stiff_key]] == pytest.approx([10.0, 10.0])


def test_builder_writes_twist_per_degree_like_bending():
    from digitalmodel.solvers.orcaflex.modular_generator.builders.riser_lines_builder import (
        RiserLinesBuilder,
    )
    from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import EndConnection

    end = EndConnection(type="fixed", position=[0, 0, 0], bending_stiffness=12.5,
                        twisting_stiffness=12.5)
    assert RiserLinesBuilder._end_stiffness(end) == pytest.approx(0.2181661565, rel=1e-9)
    assert RiserLinesBuilder._twisting_stiffness(end) == pytest.approx(0.2181661565, rel=1e-9)
    inf = EndConnection(type="fixed", position=[0, 0, 0], twisting_stiffness=math.inf)
    assert RiserLinesBuilder._twisting_stiffness(inf) == "Infinity"
    blank = EndConnection(type="fixed", position=[0, 0, 0])
    assert RiserLinesBuilder._twisting_stiffness(blank) is None


# Fix round 2, point 2: a boolean is not a twisting stiffness.

@pytest.mark.parametrize("bad", [True, False, np.True_, np.False_, np.ma.masked,
                                 np.timedelta64(8, "s"), datetime.timedelta(seconds=8),
                                 datetime.datetime(2026, 1, 1), 8 + 0j, [], math.nan,
                                 -1.0, -math.inf, "8 m"], ids=repr)
def test_end_connection_refuses_a_bad_twisting_stiffness(bad):
    from pydantic import ValidationError

    from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import EndConnection

    with pytest.raises((TypeError, ValueError, ValidationError)):
        EndConnection(type="fixed", position=[0, 0, 0], twisting_stiffness=bad)


@pytest.mark.parametrize("good, expected", [(None, None), (0, 0.0), (np.int32(5), 5.0),
                                            (math.inf, math.inf), ("12", 12.0)], ids=repr)
def test_end_connection_accepts_a_twisting_stiffness(good, expected):
    from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import EndConnection

    end = EndConnection(type="fixed", position=[0, 0, 0], twisting_stiffness=good)
    assert end.twisting_stiffness == expected


# Follow-up (gamma): a torsion line with non-zero gamma is refused, not dropped.

def test_extract_tower_refuses_nonzero_gamma_on_a_torsion_line(tmp_path):
    source = _a03_copy(tmp_path, lambda inc: _set_tower_twist(inc, "Infinity", gamma=15))
    with pytest.raises(ValueError, match="ConnectionGamma"):
        extract_tower(source, "Top Can")


# Follow-up (JSON): an infinite end stiffness survives model_dump_json.

def test_infinite_end_stiffness_survives_json():
    from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import EndConnection

    end = EndConnection(type="fixed", position=[0, 0, 0], bending_stiffness=math.inf,
                        twisting_stiffness=math.inf)
    back = EndConnection.model_validate_json(end.model_dump_json())
    assert back.twisting_stiffness == math.inf
    assert back.bending_stiffness == math.inf
