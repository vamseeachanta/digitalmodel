"""windIO v2 rotor to OrcaFlex 12.0 beam blades (digitalmodel #4820).

No OrcaFlex licence is used. The turbine is the public IEA 15 MW reference. Data
names were read from the turbine data list of the OrcFxAPI 12.0 package.
"""

from __future__ import annotations

import copy
from pathlib import Path

import numpy as np
import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex import windio_orcaflex
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders.generic_builder import (
    GenericModelBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.post_validator import (
    PostGenerationValidator,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.beam_blade import BeamBlade
from digitalmodel.solvers.orcaflex.modular_generator.schema.generic import GenericTurbine
from digitalmodel.solvers.orcaflex.windio_orcaflex import (
    dropped_couplings,
    principal_axes,
    to_orcaflex,
)
from digitalmodel.solvers.orcaflex.windio_reader import (
    UNITS,
    WindioError,
    read_windio_rotor,
)
from digitalmodel.solvers.orcaflex.yaml_validator import OrcaFlexYAMLValidator

REPO = Path(__file__).resolve().parents[4]
WINDIO = REPO / "tests/fixtures/windio/iea15_rotor_v2.yaml"
EXAMPLES = REPO / "docs/domains/orcaflex/examples"
EXAMPLE = EXAMPLES / "modular/typed/iea15_beam_rotor/spec.yml"
K03 = EXAMPLES / "raw/K03/K03 15MW semi-sub FOWT.yml"
GOLDEN = Path(__file__).parent / "goldens/typed/iea15_beam_rotor"
LOADER = getattr(yaml, "CSafeLoader", yaml.SafeLoader)


def _load(path: Path):
    return yaml.load(path.read_text(encoding="utf-8-sig"), Loader=LOADER)


@pytest.fixture(scope="module")
def source():
    return _load(WINDIO)


@pytest.fixture(scope="module")
def rotor():
    return read_windio_rotor(WINDIO)


@pytest.fixture(scope="module")
def converted(rotor):
    return to_orcaflex(rotor, "IEA 15MW")


@pytest.fixture(scope="module")
def profile(converted):
    return {k: np.array(v) for k, v in converted.turbine["beam_blade"]["profile"].items()}


@pytest.fixture
def changed(source, tmp_path):
    """Read the public file after one change."""
    def read(change, **kwargs):
        data = copy.deepcopy(source)
        change(data)
        path = tmp_path / "turbine.yaml"
        path.write_text(yaml.safe_dump(data), encoding="utf-8")
        return read_windio_rotor(path, **kwargs)
    return read


def _beam(data):
    return data["components"]["blade"]["structure"]["elastic_properties"]


# --- reader -----------------------------------------------------------------

def test_reader_returns_blade_hub_and_aerofoils(rotor):
    assert (rotor.blade_count, rotor.upwind, rotor.cone_angle) == (3, True, 4.0)
    assert rotor.hub_radius == pytest.approx(3.97)
    assert rotor.hub_mass == pytest.approx(73758.11)
    assert rotor.blade.reference_axis.values[-1] == pytest.approx([-4, 0, 117])
    assert rotor.blade.chord.values[0] == pytest.approx(5.2)
    assert rotor.blade.stiffness.values.shape == (26, 6, 6)
    assert {a.name for a in rotor.aerofoils} >= {"circular", "FFA-W3-211"}
    assert UNITS["stiffness"] == "N, N.m, N.m2" and UNITS["twist"] == "deg"


def test_polars_cover_the_circle_and_close(rotor):
    for aerofoil in rotor.aerofoils:
        polar = aerofoil.polar
        assert (polar[0, 0], polar[-1, 0]) == (-180, 180)
        assert np.all(np.diff(polar[:, 0]) > 0)
        assert np.array_equal(polar[0, 1:], polar[-1, 1:])


def test_damping_ratios_are_reported_not_dropped_silently(rotor):
    assert any("damping" in note for note in rotor.notes)


def _version_one(data):
    data["windIO_version"] = "1.0"


def _no_stiffness(data):
    del _beam(data)["stiffness_matrix"]


def _turned_section(data):
    """Section x towards the trailing edge, as the schema text has it."""
    k = _beam(data)["stiffness_matrix"]
    k["K44"], k["K55"] = k["K55"], k["K44"]
    k["K34"], k["K35"] = k["K35"], k["K34"]


def _short_column(data):
    _beam(data)["inertia_matrix"]["mass"].pop()


def _grid_short_of_tip(data):
    data["components"]["blade"]["outer_shape"]["chord"]["grid"][-1] = 0.999


def _unknown_aerofoil(data):
    data["components"]["blade"]["outer_shape"]["airfoils"][2]["name"] = "missing"


def _open_polar(data):
    data["airfoils"][1]["polars"][0]["re_sets"][0]["cl"]["values"][-1] = 0.5


@pytest.mark.parametrize("change, message", [
    (_version_one, "version"),
    (_no_stiffness, "stiffness_matrix"),
    (_turned_section, "suction side"),
    (_short_column, "different lengths"),
    (_grid_short_of_tip, "from 0"),
    (_unknown_aerofoil, "not in the file"),
    (_open_polar, "differ at -180"),
])
def test_unusable_files_are_refused(changed, change, message):
    with pytest.raises(WindioError, match=message):
        changed(change)


def test_reynolds_number_must_be_chosen(changed):
    def two_sets(data):
        sets = data["airfoils"][2]["polars"][0]["re_sets"]
        sets.append({**copy.deepcopy(sets[0]), "re": 1.0e6})
        sets[1]["cd"]["values"] = [2 * v for v in sets[1]["cd"]["values"]]

    with pytest.raises(WindioError, match="Reynolds"):
        changed(two_sets)
    low, high = (next(a for a in changed(two_sets, reynolds=re).aerofoils
                      if a.name == "FFA-W3-211").polar for re in (1e6, 1e7))
    assert low[:, 2] == pytest.approx(2 * high[:, 2])


def test_polar_sets_are_blended_by_weight(changed):
    def blend(data):
        aerofoil = data["airfoils"][2]
        second = copy.deepcopy(aerofoil["polars"][0])
        second["configuration"] = "rough"
        second["re_sets"][0]["cd"]["values"] = [
            v + 0.1 for v in second["re_sets"][0]["cd"]["values"]]
        aerofoil["polars"].append(second)
        for use in data["components"]["blade"]["outer_shape"]["airfoils"]:
            if use["name"] == aerofoil["name"]:
                use.update(configuration=["default", "rough"], weight=[0.7, 0.3])

    name = "FFA-W3-211"
    plain = next(a for a in read_windio_rotor(WINDIO).aerofoils if a.name == name)
    mixed = next(a for a in changed(blend).aerofoils if a.name == name)
    assert mixed.polar[:, 2] == pytest.approx(plain.polar[:, 2] + 0.03)


# --- conversion -------------------------------------------------------------

def _axes(angle):
    c, s = np.cos(np.radians(angle)), np.sin(np.radians(angle))
    return np.array([[c, -s], [s, c]])  # rows: first and second axis


def test_profile_rebuilds_the_windio_matrices(rotor, profile):
    """Put the OrcaFlex values back together about the windIO reference axis."""
    blade = rotor.blade
    span = np.interp(blade.stiffness.grid, blade.reference_axis.grid,
                     blade.reference_axis.values[:, 2])
    for g, z in enumerate(span):
        row = int(np.argmin(np.abs(profile["station"] - z)))
        p = {k: v[row] for k, v in profile.items()}
        assert p["station"] == pytest.approx(z, abs=1e-3)
        twist = p["aerodynamic_twist"]
        to_chord = _axes(twist)

        def tensor(x, y, angle):
            axes = _axes(p[angle] - twist)
            return axes.T @ np.diag([p[x], p[y]]) @ axes

        shear = tensor("kx_ga", "ky_ga", "shear_twist")
        bend = tensor("ei_x", "ei_y", "structural_twist")
        xn, yn = to_chord @ [p["neutral_axis_offset_x"], p["neutral_axis_offset_y"]]
        arm = to_chord @ [p["shear_centre_offset_x"], p["shear_centre_offset_y"]]
        lever = np.array([-arm[1], arm[0]])
        k = np.zeros((6, 6))
        k[:2, :2] = shear
        k[:2, 5] = k[5, :2] = shear @ lever
        k[5, 5] = p["gj"] + lever @ shear @ lever
        k[2, 2] = p["ea"]
        k[2, 3] = k[3, 2] = p["ea"] * yn
        k[2, 4] = k[4, 2] = -p["ea"] * xn
        k[3:5, 3:5] = bend + p["ea"] * np.array([[yn * yn, -xn * yn], [-xn * yn, xn * xn]])
        want = blade.stiffness.values[g] / 1000
        scale = np.sqrt(np.outer(np.diag(want), np.diag(want)))
        # Nearly round sections keep their neighbour's axes, which costs up to 1 %.
        round_section = min(p["ei_x"], p["ei_y"]) / max(p["ei_x"], p["ei_y"]) > 0.97
        assert np.max(np.abs(k - want) / scale) < (0.01 if round_section else 1e-5), z

        com = to_chord @ [p["com_offset_x"], p["com_offset_y"]]
        mass = p["mass_per_unit_length"] * 1000
        polar = mass * p["radius_of_gyration_z"] ** 2
        about_x = polar / (1 + p["radius_of_gyration_ratio"] ** 2)
        axes = _axes(p["inertia_twist"] - twist)
        inertia = axes.T @ np.diag([about_x, polar - about_x]) @ axes
        edge, flap, product = blade.inertia.values[g]
        rebuilt = [inertia[0, 0] + mass * com[1] ** 2, inertia[1, 1] + mass * com[0] ** 2,
                   -inertia[0, 1] + mass * com[0] * com[1]]
        assert rebuilt == pytest.approx([edge, flap, product], abs=0.01 * edge)


def test_profile_agrees_with_the_orcaflex_15mw_blade(profile):
    """K03 holds the same reference blade, converted by others for OrcaFlex 11."""
    turbine = _load(K03)["Turbines"][0]
    key = next(k for k in turbine if k.startswith("BladeProfile"))
    names = [n.strip().removeprefix("BladeProfile") for n in key.split(",")]
    k03 = dict(zip(names, np.array(turbine[key], dtype=float).T))

    def both(theirs, ours, z):
        return (np.interp(z, k03["Arclength"], k03[theirs]),
                np.interp(z, profile["station"], profile[ours]))

    for z in (12, 60, 90):
        for theirs, ours in (("EIx", "ei_x"), ("EIy", "ei_y"), ("EA", "ea"), ("GJ", "gj"),
                             ("Chord", "chord"),
                             ("RadiusOfGyrationRatio", "radius_of_gyration_ratio")):
            a, b = both(theirs, ours, z)
            assert b == pytest.approx(a, rel=0.02), (theirs, z)
        for theirs, ours in (("AerodynamicTwist", "aerodynamic_twist"),
                             ("StructuralTwist", "structural_twist"),
                             ("InertiaTwist", "inertia_twist")):
            a, b = both(theirs, ours, z)
            assert b == pytest.approx(a, abs=0.2), (theirs, z)
        # K03 measures along the chord from the leading edge, in % of chord.
        chord, twist = both("Chord", "chord", z)[1], both("AerodynamicTwist",
                                                          "aerodynamic_twist", z)[1]
        for item, ours in (("COM", "com"), ("NeutralAxis", "neutral_axis"),
                           ("ShearCentre", "shear_centre")):
            x, y = _axes(twist) @ [np.interp(z, profile["station"], profile[f"{ours}_offset_{a}"])
                                   for a in "xy"]
            y += np.interp(z, profile["station"], profile["reference_axis_offset_y"])
            for got, axis in ((x, "X"), (y, "Y")):
                want = np.interp(z, k03["Arclength"], k03[f"{item}Offset{axis}"]) / 100 * chord
                assert got == pytest.approx(want, abs=0.012 * chord), (item, axis, z)


def test_blade_mass(profile):
    steps = np.diff(profile["station"])
    mass = profile["mass_per_unit_length"]
    assert np.sum(steps * (mass[1:] + mass[:-1]) / 2) == pytest.approx(66.9, abs=0.1)


def test_principal_axes_follow_the_blade():
    """A turn of 60 degrees along the blade is not cut at 45."""
    angles = np.linspace(60, 0, 13)
    tensors = np.array([_axes(a).T @ np.diag([4.0, 1.0]) @ _axes(a) for a in angles])
    found = principal_axes(tensors)
    assert found.angle == pytest.approx(angles)
    assert found.x == pytest.approx(4) and found.y == pytest.approx(1)


def test_twist_does_not_jump_at_the_round_root(profile):
    for name in ("structural_twist", "inertia_twist", "shear_twist"):
        assert np.max(np.abs(np.diff(profile[name]))) < 5, name


def test_wing_types_sit_where_the_blade_has_their_thickness(converted, profile, rotor):
    thickness = {a.name: 100 * a.thickness for a in rotor.aerofoils}
    rows = converted.turbine["beam_blade"]["wing_types"]
    assert rows[0] == {"station": 0.0, "wing_type": "circular"}
    assert rows[-1]["wing_type"] == "FFA-W3-211"
    for row in rows[1:]:
        at = np.interp(row["station"], profile["station"], profile["thickness"])
        assert at == pytest.approx(thickness[row["wing_type"]], abs=0.5)
    assert [w["name"] for w in converted.wing_types] == [r["wing_type"] for r in rows]


def test_downwind_rotor_cones_the_other_way(changed):
    def downwind(data):
        data["assembly"]["rotor_orientation"] = "Downwind"

    turbine = to_orcaflex(changed(downwind)).turbine
    assert turbine["properties"]["PreConeAngle"] == -4


def test_bend_twist_coupling_is_refused_unless_accepted(changed):
    def couple(data):
        k = _beam(data)["stiffness_matrix"]
        k["K56"] = [0.1 * (a * b) ** 0.5 for a, b in zip(k["K55"], k["K66"])]

    rotor = changed(couple)
    assert dropped_couplings(rotor.blade.stiffness.values) == {"K56": pytest.approx(0.1)}
    with pytest.raises(WindioError, match="K56"):
        to_orcaflex(rotor)
    assert any("K56" in n for n in to_orcaflex(rotor, accept_lost_coupling=True).notes)


# --- typed blade and generated model -----------------------------------------

@pytest.fixture
def blade(converted):
    return copy.deepcopy(converted.turbine["beam_blade"])


def test_choices_come_before_the_data_they_make_available(blade):
    """OrcaFlex reads a file in order and refuses data that is still hidden."""
    order = list(BeamBlade(**blade).native_properties())
    table = next(k for k in order if k.startswith("BladeProfileStation"))
    for first, second in (
        ("DOFType", "RayleighDampingCoefficients"),
        ("DOFType", "ShapeFunctionType"),
        ("ShapeFunctionType", table),
        ("Elements", "ElementCount"),
        ("AeroCalculations", "AeroCalculationsPerElement"),
        ("BladeProfileSpecifiedBy", table),
        ("BladeProfileDatum", table),
        ("BladeWingTypeBlendedBy", "BladeWingTypeStation, BladeWingType"),
    ):
        assert order.index(first) < order.index(second), (first, second)


def test_shear_data_only_for_timoshenko_elements(blade):
    blade["shape_function"] = "Euler-Bernoulli"
    native = BeamBlade(**blade).native_properties()
    table = next(k for k in native if k.startswith("BladeProfileStation"))
    assert "kxGA" not in table and "ShearTwist" not in table
    assert all(len(row) == len(table.split(",")) for row in native[table])


def _drop_shear(b):
    del b["profile"]["kx_ga"]


def _short_of_tip(b):
    b["profile"]["station"][-1] -= 0.1


def _zero_stiffness(b):
    b["profile"]["ei_y"][5] = 0


def _short_table(b):
    b["profile"]["gj"].pop()


def _axis_off_root(b):
    b["reference_axis"]["x"][0] = 0.1


def _wing_type_past_tip(b):
    b["wing_types"][-1]["station"] = 200


def _flat_thickness(b):
    b["wing_types"].append({"station": 117, "wing_type": "FFA-W3-211"})


@pytest.mark.parametrize("change, message", [
    (_drop_shear, "Timoshenko"), (_short_of_tip, "blade tip"),
    (_zero_stiffness, "greater than zero"), (_short_table, "rows"),
    (_axis_off_root, "0, 0, 0"), (_wing_type_past_tip, "beyond"),
    (_flat_thickness, "one way"),
])
def test_bad_blade_data_is_refused(blade, change, message):
    change(blade)
    with pytest.raises(ValidationError, match=message):
        BeamBlade(**blade)


def test_old_blade_data_cannot_be_mixed_in(blade):
    turbine = GenericTurbine(name="T", beam_blade=blade,
                             properties={"BladeSections": [], "BladeCount": 3})
    with pytest.raises(ValueError, match="BladeSections"):
        GenericModelBuilder._merge_object(turbine)


def test_turbine_without_beam_blade_is_unchanged():
    assert GenericModelBuilder._merge_object(
        GenericTurbine(name="T", connection="Fixed", properties={"BladeCount": 3})
    ) == {"Name": "T", "Connection": "Fixed", "BladeCount": 3}


def test_example_spec_holds_the_converter_output(rotor):
    """The example cannot drift away from the converter."""
    spec = _load(EXAMPLE)["generic"]
    turbine = spec["turbines"][0]
    again = to_orcaflex(rotor, "IEA 15MW",
                        rayleigh_damping=turbine["beam_blade"]["rayleigh_damping"])
    assert turbine["beam_blade"] == again.turbine["beam_blade"]
    assert again.turbine["properties"].items() <= turbine["properties"].items()
    assert spec["wing_types"] == again.wing_types


def test_example_generates_a_valid_model(tmp_path):
    generator = ModularModelGenerator(EXAMPLE)
    generator.generate(tmp_path)
    includes = tmp_path / "includes"
    assert {p.name for p in includes.glob("*.yml")} == {p.name for p in GOLDEN.glob("*.yml")}
    for golden in GOLDEN.glob("*.yml"):
        assert _load(includes / golden.name) == _load(golden), golden.name
    assert PostGenerationValidator().validate_directory(includes) == []
    for path in (tmp_path / "master.yml", *includes.glob("*.yml")):
        assert OrcaFlexYAMLValidator().validate_file(path).errors == [], path.name


def test_command_line_writes_the_rotor(tmp_path, capsys):
    output = tmp_path / "rotor.yml"
    assert windio_orcaflex.main([str(WINDIO), str(output), "--elements", "12"]) == 0
    data = _load(output)
    assert data["turbines"][0]["beam_blade"]["element_count"] == 12
    assert len(data["wing_types"]) == 8
    assert "damping" in capsys.readouterr().out


def test_command_line_explains_a_bad_file(tmp_path, capsys):
    bad = tmp_path / "old.yaml"
    bad.write_text("windIO_version: '1.0'\n", encoding="utf-8")
    with pytest.raises(SystemExit):
        windio_orcaflex.main([str(bad), str(tmp_path / "out.yml")])
    assert "version" in capsys.readouterr().err


@pytest.mark.parametrize("axis", ["x", "y"])
def test_offset_peak_station(changed, axis):
    def peak(data):
        data["components"]["blade"]["outer_shape"][f"section_offset_{axis}"] = {
            "grid": [0, .35, .37, .39, 1], "values": [0, 0, .15, 0, 0]}
    profile = to_orcaflex(changed(peak), "Rotor").turbine["beam_blade"]["profile"]
    assert max(abs(v) for v in profile[f"reference_axis_offset_{axis}"]) == pytest.approx(.15)


@pytest.mark.parametrize("coefficient", ["cl", "cd", "cm"])
@pytest.mark.parametrize("angles", [[-180, 10, 0, 180], [-180, 0, 0, 180]])
def test_invalid_polar_angles(changed, coefficient, angles):
    def scramble(data):
        polar = data["airfoils"][2]["polars"][0]["re_sets"][0]
        polar[coefficient] = {"grid": angles, "values": [0, 1, 0, 0]}
    with pytest.raises(WindioError):
        changed(scramble)


@pytest.mark.parametrize("weights", [[1.5, -.5], [float("nan"), .5]])
def test_invalid_blend(changed, weights):
    def blend(data):
        use = data["components"]["blade"]["outer_shape"]["airfoils"][0]
        use.update(configuration=["default", "default"], weight=weights)
    with pytest.raises(WindioError):
        changed(blend)


@pytest.mark.parametrize("path,value", [
    ("assembly.rotor_orientation", None), ("assembly.number_of_blades", 2.9),
    ("components.hub.diameter", -7.94), ("components.hub.elastic_properties.mass", float("nan")),
    ("components.drivetrain.gearbox.gear_ratio", 0),
    ("components.drivetrain.gearbox.gear_ratio", 1001),
])
def test_invalid_rotor_inputs(changed, path, value):
    def edit(data):
        *parents, key = path.split(".")
        for part in parents:
            data = data[part]
        data[key] = value
    with pytest.raises(WindioError):
        changed(edit)


@pytest.mark.parametrize("spelling, upwind", [
    ("Upwind", True), ("upwind", True), ("UPWIND", True),
    ("Downwind", False), ("downwind", False), ("DOWNWIND", False),
])
def test_documented_rotor_orientations(changed, spelling, upwind):
    def edit(data):
        data["assembly"]["rotor_orientation"] = spelling
    assert changed(edit).upwind is upwind


@pytest.mark.parametrize("value", ["uPwind", "Sidewind", "", " upwind", True, 1, ["Upwind"]])
def test_unknown_rotor_orientation(changed, value):
    def edit(data):
        data["assembly"]["rotor_orientation"] = value
    with pytest.raises(WindioError):
        changed(edit)
