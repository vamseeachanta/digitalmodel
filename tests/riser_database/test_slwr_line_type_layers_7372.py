"""Per-line-type lining and seabed friction of the SLWR row (follow-up to #7372).

The A05 "Lazy wave with FPSO" example (Orcina, OrcaFlex 11.5e; converted copy
in ``docs/domains/orcaflex/examples/modular/A05/``, ``includes/05_line_types.yml``)
gives the ``Flex joint`` line type ``CoatingThickness: 0`` and
``LiningThickness: 0``; only ``Lazy Straked`` and ``Lazy Bare`` carry a
0.01 ft lining. ``Lazy Buoyed`` has ``SeabedLateralFrictionCoefficient: 0.5``
and ``SeabedAxialFrictionCoefficient: ~``; the OrcaFlex help ("Seabed
friction coefficients") says "~" means the lateral coefficient is used for
all directions, so its axial coefficient is 0.5, not the 0.3 of the other
line types.

Expected flex-joint values: steel only, 7850 x pi/4 x (0.3048^2 - 0.254^2)
= 7850 x 0.0222951 = 175.017 kg/m, ID 0.254 m, OD 0.3048 m.
"""

from __future__ import annotations

import copy
import datetime
import json
import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.riser_database.slwr_cases import (
    SCHEMA_VERSION,
    SOURCE_FIELDS,
    expand_cases,
    homogeneous_line_properties,
    load_slwr_rows,
    source_value,
    to_modular_spec,
)

ROOT = Path(__file__).resolve().parents[2]
FT = 0.3048
# Catalogue line type -> example line type name.
EXAMPLE_NAMES = {"flex_joint": "Flex joint", "straked": "Lazy Straked",
                 "bare": "Lazy Bare", "buoyed": "Lazy Buoyed"}


@pytest.fixture(scope="module")
def rows():
    return load_slwr_rows()


@pytest.fixture(scope="module")
def example_line_types(rows):
    path = ROOT / rows[0]["source_dir"] / "includes" / "05_line_types.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    return {item["Name"]: item for item in data["LineTypes"]}


@pytest.fixture(scope="module")
def case(rows):
    return expand_cases(rows, water_depths_m=[899.16],
                        waves=[{"name": "s", "height_m": 7.62, "period_s": 18.0}],
                        contents=[{"name": "op", "density_kg_m3": None}])[0]


def _written(case):
    return {lt["name"]: lt for lt in to_modular_spec(case)["riser"]["line_types"]}


def test_flex_joint_has_no_lining_or_coating(rows, example_line_types):
    source = example_line_types["Flex joint"]
    assert source["LiningThickness"] == 0 and source["CoatingThickness"] == 0
    props = homogeneous_line_properties(rows[0], "flex_joint")
    steel = 7850.0 * math.pi / 4 * (0.3048**2 - 0.254**2)
    assert steel == pytest.approx(175.017, abs=5e-4)
    assert props["mass_per_length_kg_m"] == pytest.approx(steel, rel=1e-6)
    assert props["inner_diameter_m"] == pytest.approx(0.254, rel=1e-12)
    assert props["outer_diameter_m"] == pytest.approx(0.3048, rel=1e-12)


def test_bare_and_straked_keep_the_lining(rows):
    # Lining 0.01 ft = 3.048 mm inside the 0.254 m ID: bore 0.247904 m,
    # mass 480.554 x pi/4 x (0.254^2 - 0.247904^2) = 1.155 kg/m.
    for kind in ("bare", "straked"):
        props = homogeneous_line_properties(rows[0], kind)
        assert props["inner_diameter_m"] == pytest.approx(0.247904, rel=1e-9)
    bare = homogeneous_line_properties(rows[0], "bare")
    assert bare["mass_per_length_kg_m"] == pytest.approx(175.018 + 4.769 + 1.155, abs=0.01)


@pytest.mark.parametrize("kind", ["flex_joint", "straked", "bare"])
def test_lining_thickness_per_line_type_is_read_back(rows, kind):
    field = f"lining.thickness_m.{kind}"
    assert field in SOURCE_FIELDS
    expected = source_value(ROOT / rows[0]["source_dir"], field)
    assert rows[0]["lining"]["thickness_m"][kind] == pytest.approx(expected, rel=1e-9, abs=1e-12)


@pytest.mark.parametrize("kind", ["flex_joint", "straked", "bare", "buoyed"])
@pytest.mark.parametrize("direction", ["lateral", "axial"])
def test_friction_per_line_type_is_read_back(rows, kind, direction):
    field = f"seabed.friction.{kind}.{direction}"
    assert field in SOURCE_FIELDS
    expected = source_value(ROOT / rows[0]["source_dir"], field)
    assert rows[0]["seabed"]["friction"][kind][direction] == pytest.approx(expected, rel=1e-12)


def test_one_lining_density_serves_straked_and_bare(rows, example_line_types):
    # 30 lb/ft3 x 16.018463 = 480.554 kg/m3 for both lined line types.
    for name in ("Lazy Straked", "Lazy Bare"):
        density = example_line_types[name]["LiningMaterialDensity"] * 0.45359237 / FT**3
        assert rows[0]["lining"]["density_kg_m3"] == pytest.approx(density, rel=1e-6)


def test_source_value_refuses_malformed_text(rows, tmp_path):
    import shutil
    source_dir = tmp_path / "A05"
    shutil.copytree(ROOT / rows[0]["source_dir"], source_dir)
    path = source_dir / "includes" / "05_line_types.yml"
    text = path.read_text(encoding="utf-8")
    for bad in ("abc", ".nan", "true"):
        path.write_text(text.replace("SeabedLateralFrictionCoefficient: 0.5",
                                     f"SeabedLateralFrictionCoefficient: {bad}", 1),
                        encoding="utf-8")
        with pytest.raises((TypeError, ValueError)):
            source_value(source_dir, "seabed.friction.flex_joint.lateral")


def test_tilde_axial_friction_resolves_to_lateral(rows):
    source_dir = ROOT / rows[0]["source_dir"]
    assert source_value(source_dir, "seabed.friction.buoyed.axial") == 0.5
    assert source_value(source_dir, "seabed.friction.bare.axial") == 0.3


def test_written_line_types_equal_the_example_field_by_field(case, example_line_types):
    """One check of every written line type against its example line type."""
    written = _written(case)
    assert set(written) == set(EXAMPLE_NAMES)
    for kind, name in EXAMPLE_NAMES.items():
        source, lt = example_line_types[name], written[kind]
        lateral = source["SeabedLateralFrictionCoefficient"]
        axial = source["SeabedAxialFrictionCoefficient"]
        assert lt["seabed_lateral_friction"] == lateral, kind
        assert lt["seabed_axial_friction"] == (lateral if axial is None else axial), kind
        lining = source.get("LiningThickness", 0) or 0
        if kind == "buoyed":
            # The catalogue holds the buoyed diameters to 1e-6 m.
            assert lt["inner_diameter"] == pytest.approx(source["ID"] * FT, abs=1e-6)
            assert lt["outer_diameter"] == pytest.approx(source["OD"] * FT, abs=1e-6)
        else:
            assert lt["inner_diameter"] == pytest.approx((source["ID"] - 2 * lining) * FT,
                                                          rel=1e-9), kind
            assert lt["stress_id"] == pytest.approx(source["ID"] * FT, rel=1e-9), kind
            assert lt["stress_od"] == pytest.approx(source["OD"] * FT, rel=1e-9), kind
    assert written["flex_joint"]["outer_diameter"] == pytest.approx(0.3048, rel=1e-12)
    assert written["flex_joint"]["mass_per_length"] == pytest.approx(0.175017, abs=5e-7)
    assert written["buoyed"]["seabed_axial_friction"] == 0.5


# --- Input domain -----------------------------------------------------------

BAD_SCALARS = [float("nan"), float("inf"), None, True, np.bool_(True),
               np.timedelta64(1, "s"), datetime.timedelta(seconds=1),
               datetime.datetime(2026, 1, 1), 1 + 0j, "0.3", "abc", np.ma.masked]


def _with(row, path, value):
    row = copy.deepcopy({k: v for k, v in row.items() if k != "citation"})
    target = row
    for part in path[:-1]:
        target = target[part]
    target[path[-1]] = value
    return row


PROPERTY_PATHS = [("pipe", "outer_diameter_m"), ("pipe", "inner_diameter_m"),
                  ("pipe", "steel_density_kg_m3"), ("pipe", "youngs_modulus_pa"),
                  ("lining", "density_kg_m3"), ("lining", "thickness_m", "bare"),
                  ("coating_bare", "thickness_m"), ("coating_bare", "density_kg_m3")]


@pytest.mark.parametrize("path", PROPERTY_PATHS, ids=".".join)
@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_line_properties_refuse_non_real_inputs(rows, path, bad):
    with pytest.raises((TypeError, ValueError)):
        homogeneous_line_properties(_with(rows[0], path, bad), "bare")


@pytest.mark.parametrize("path", [("pipe", "outer_diameter_m"), ("lining", "density_kg_m3")])
def test_line_properties_refuse_zero_and_negative(rows, path):
    for bad in (0.0, -1.0):
        with pytest.raises(ValueError):
            homogeneous_line_properties(_with(rows[0], path, bad), "bare")


def test_line_properties_refuse_a_lining_that_closes_the_bore(rows):
    with pytest.raises(ValueError, match="bore"):
        homogeneous_line_properties(_with(rows[0], ("lining", "thickness_m", "bare"), 0.127),
                                    "bare")
    with pytest.raises(ValueError):
        homogeneous_line_properties(_with(rows[0], ("lining", "thickness_m", "bare"), -0.001),
                                    "bare")


def test_line_properties_refuse_id_at_or_above_od(rows):
    with pytest.raises(ValueError, match="inner diameter"):
        homogeneous_line_properties(_with(rows[0], ("pipe", "inner_diameter_m"), 0.3048), "bare")


@pytest.mark.parametrize("kind", ["buoyed", "", None, 1, "Bare"])
def test_line_properties_refuse_an_unknown_kind(rows, kind):
    with pytest.raises(ValueError, match="kind"):
        homogeneous_line_properties(rows[0], kind)


def test_line_properties_refuse_a_missing_column(rows):
    row = copy.deepcopy(rows[0])
    del row["lining"]
    with pytest.raises(KeyError):
        homogeneous_line_properties(row, "bare")
    row = copy.deepcopy(rows[0])
    del row["lining"]["thickness_m"]["flex_joint"]
    with pytest.raises(KeyError):
        homogeneous_line_properties(row, "flex_joint")


def test_line_properties_accept_numpy_numbers(rows):
    row = _with(rows[0], ("pipe", "steel_density_kg_m3"), np.int64(7850))
    row["lining"]["thickness_m"]["bare"] = np.float32(0.003048)
    got = homogeneous_line_properties(row, "bare")
    want = homogeneous_line_properties(rows[0], "bare")
    assert got["mass_per_length_kg_m"] == pytest.approx(want["mass_per_length_kg_m"], rel=1e-6)
    assert type(got["mass_per_length_kg_m"]) is float


@pytest.mark.parametrize("bad", BAD_SCALARS + [-0.1], ids=repr)
@pytest.mark.parametrize("direction", ["lateral", "axial"])
def test_bridge_refuses_bad_friction(case, bad, direction):
    broken = copy.deepcopy(case)
    broken["soil"]["friction"]["buoyed"][direction] = bad
    with pytest.raises((TypeError, ValueError)):
        to_modular_spec(broken)


def test_bridge_accepts_numpy_friction(case):
    good = copy.deepcopy(case)
    good["soil"]["friction"]["buoyed"]["axial"] = np.float64(0.5)
    good["soil"]["friction"]["bare"]["axial"] = np.int64(0)
    written = _written(good)
    assert written["buoyed"]["seabed_axial_friction"] == 0.5
    assert written["bare"]["seabed_axial_friction"] == 0.0


def test_bridge_accepts_int32_friction_and_refuses_a_missing_line_type(case):
    good = copy.deepcopy(case)
    good["soil"]["friction"]["straked"]["lateral"] = np.int32(1)
    assert _written(good)["straked"]["seabed_lateral_friction"] == 1.0
    del good["soil"]["friction"]["straked"]
    with pytest.raises(KeyError):
        to_modular_spec(good)


# --- Review round 2 ------------------------------------------------------------

def test_friction_edit_stays_in_its_own_case(rows):
    """Point 1: one friction record per case, its own copy."""
    a, b = expand_cases(rows, water_depths_m=[899.16, 950],
                        waves=[{"name": "s", "height_m": 7.62, "period_s": 18.0}],
                        contents=[{"name": "op", "density_kg_m3": None}])
    a["soil"]["friction"]["buoyed"]["axial"] = 0.2
    assert _written(a)["buoyed"]["seabed_axial_friction"] == 0.2
    assert b["soil"]["friction"]["buoyed"]["axial"] == 0.5
    assert _written(b)["buoyed"]["seabed_axial_friction"] == 0.5
    assert rows[0]["seabed"]["friction"]["buoyed"]["axial"] == 0.5
    again = expand_cases(rows, water_depths_m=[899.16],
                         waves=[{"name": "s", "height_m": 7.62, "period_s": 18.0}],
                         contents=[{"name": "op", "density_kg_m3": None}])[0]
    assert _written(again)["buoyed"]["seabed_axial_friction"] == 0.5
    # The line types carry no second copy that could disagree with the soil.
    assert all("seabed_axial_friction" not in lt for lt in a["materials"]["line_types"].values())


def _version_one(target):
    """The pre-#7372 shape: scalar lining thickness and one friction pair."""
    data = json.loads((target / "data.json").read_text())
    schema = json.loads((target / "schema.json").read_text())
    data["schema_version"] = 1
    schema["properties"]["schema_version"] = {"const": 1}
    row = data["records"][0]
    row["lining"]["thickness_m"] = 0.003048
    seabed = row["seabed"]
    seabed.pop("friction")
    seabed.update(lateral_friction=0.5, axial_friction=0.3)
    item = schema["$defs"]["record"]["properties"]
    item["lining"] = {"$ref": "#/$defs/layer"}
    sb = item["seabed"]
    sb["required"] = [k for k in sb["required"] if k != "friction"] + ["lateral_friction",
                                                                        "axial_friction"]
    sb["properties"].pop("friction")
    sb["properties"].update(lateral_friction={"$ref": "#/$defs/nonneg"},
                            axial_friction={"$ref": "#/$defs/nonneg"})
    (target / "data.json").write_text(json.dumps(data))
    (target / "schema.json").write_text(json.dumps(schema))


def test_version_one_catalogue_is_refused_cleanly(tmp_path):
    """Point 2: a self-consistent version-1 catalogue gives CatalogueValidationError."""
    target = tmp_path / "steel_lazy_wave_risers"
    shutil.copytree(ROOT / "data" / "steel_lazy_wave_risers", target)
    _version_one(target)
    from jsonschema import Draft202012Validator
    Draft202012Validator(json.loads((target / "schema.json").read_text())).validate(
        json.loads((target / "data.json").read_text()))
    with pytest.raises(CatalogueValidationError, match="schema version"):
        load_slwr_rows(target)


def test_version_two_data_with_version_one_schema_is_refused(tmp_path):
    target = tmp_path / "steel_lazy_wave_risers"
    shutil.copytree(ROOT / "data" / "steel_lazy_wave_risers", target)
    schema = json.loads((target / "schema.json").read_text())
    schema["properties"]["schema_version"] = {"const": 1}
    (target / "schema.json").write_text(json.dumps(schema))
    with pytest.raises(CatalogueValidationError):
        load_slwr_rows(target)


def test_shipped_catalogue_is_version_two(rows):
    data = json.loads((ROOT / "data" / "steel_lazy_wave_risers" / "data.json").read_text())
    assert data["schema_version"] == SCHEMA_VERSION == 2
