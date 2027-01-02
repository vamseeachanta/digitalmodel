"""A02 steep-S umbilical assembly writer (digitalmodel #7296).

``steep_s_assembly.to_modular_spec`` writes the two A02 rows of
``data/umbilicals`` (``a02-umb-upper`` and ``a02-umb-lower``) as one
modular-generator riser: the FPSO, the 6D lumped buoy ``Arch``, the two
umbilical lines, two chain tethers and four bridles. The comparator is the
public Orcina example "A02 Steep S" held in the repository
(``docs/domains/orcaflex/examples/modular/A02/A02 Steep S/includes``): the
tests compare the specified geometry, connections and properties with native rows. No OrcaFlex licence is used and no static analysis is run.
"""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.subsea.umbilicals import steep_s_assembly as ssa

REPO = Path(__file__).resolve().parents[3]
NATIVE = REPO / "docs/domains/orcaflex/examples/modular/A02/A02 Steep S/includes"
CONNECTION_KEY = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
    "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"
)
STIFFNESS_KEY = (
    "ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
    "ConnectionTwistingStiffness, ConnectionDamping"
)
NATIVE_STIFFNESS_KEY = "ConnectionxBendingStiffness, ConnectionyBendingStiffness"
SEGMENTS_KEY = "LineType, Length, TargetSegmentLength"

# Uniform segment targets, friction and seabed stiffness are caller choices.
BRIDGE = {
    "umbilical_drag_coefficient": 1.2,
    "poisson_ratio": 0.5,
    "umbilical_segment_length_m": 0.5,
    "chain_segment_length_m": 2.5,
    "seabed_normal_stiffness_kn_m_m2": 100.0,
    "seabed_shear_stiffness_kn_m_m2": 100.0,
    "seabed_lateral_friction": 0.5,
    "seabed_axial_friction": 0.25,
}
LINES = ("Umb upper", "Umb lower", "Tether E", "Tether W",
         "Bridle NE", "Bridle SE", "Bridle NW", "Bridle SW")


def _native(file: str, key: str) -> dict[str, dict]:
    data = yaml.safe_load((NATIVE / file).read_text(encoding="utf-8"))[key]
    return {item["Name"]: item for item in data}


@pytest.fixture(scope="module")
def generated(tmp_path_factory) -> dict[str, dict]:
    out = tmp_path_factory.mktemp("a02_steep_s")
    spec = ProjectInputSpec(**ssa.to_modular_spec(BRIDGE))
    ModularModelGenerator.from_spec(spec).generate(out)

    def read(name: str, key: str) -> dict[str, dict]:
        data = yaml.safe_load((out / "includes" / name).read_text(encoding="utf-8"))
        return {item["Name"]: item for item in data[key]}

    return {"types": read("05_riser_line_types.yml", "LineTypes"),
            "lines": read("07_riser_lines.yml", "Lines"),
            "buoys": read("06_riser_buoys.yml", "6DBuoys")}


def test_every_native_assembly_line_is_written(generated):
    assert sorted(generated["lines"]) == sorted(LINES)


@pytest.mark.parametrize("name", LINES)
def test_connection_objects_and_positions_equal_native(generated, name):
    """Object and x, y, z of both ends equal the native row to 1e-9 m."""
    native = _native("07_lines.yml", "Lines")[name][CONNECTION_KEY]
    emitted = generated["lines"][name][CONNECTION_KEY]
    for got, want in zip(emitted, native, strict=True):
        assert got[0] == want[0]
        assert got[1:4] == pytest.approx(want[1:4], abs=1e-9)


@pytest.mark.parametrize("name", ("Umb upper", "Umb lower"))
def test_umbilical_end_angles_equal_native(generated, name):
    native = _native("07_lines.yml", "Lines")[name][CONNECTION_KEY]
    emitted = generated["lines"][name][CONNECTION_KEY]
    for got, want in zip(emitted, native, strict=True):
        assert got[4:7] == pytest.approx(want[4:7], abs=1e-12)


@pytest.mark.parametrize("name", ("Umb upper", "Umb lower"))
def test_umbilical_end_stiffness_is_written_as_infinity(generated, name):
    """Native: Umb upper [0, 'Infinity'], Umb lower ['Infinity', 'Infinity']."""
    native = [row[0] for row in _native("07_lines.yml", "Lines")[name][NATIVE_STIFFNESS_KEY]]
    emitted = [row[0] for row in generated["lines"][name][STIFFNESS_KEY]]
    assert emitted == native


def test_bridle_end_b_is_the_tether_end_a(generated):
    for bridle, tether in (("Bridle NE", "Tether E"), ("Bridle SE", "Tether E"),
                           ("Bridle NW", "Tether W"), ("Bridle SW", "Tether W")):
        end_b = generated["lines"][bridle][CONNECTION_KEY][1]
        assert end_b[0] == tether and end_b[8] == "End A"


@pytest.mark.parametrize("name", LINES)
def test_section_lengths_equal_native(generated, name):
    native = [row[1] for row in _native("07_lines.yml", "Lines")[name][SEGMENTS_KEY]]
    emitted = [row[1] for row in generated["lines"][name][SEGMENTS_KEY]]
    assert emitted == pytest.approx(native, abs=1e-12)


def test_arch_buoy_equals_native(generated):
    native = _native("08_buoys.yml", "6DBuoys")["Arch"]
    arch = generated["buoys"]["Arch"]
    assert arch["Connection"] == native["Connection"] == "Free"
    for key in ("InitialPosition", "InitialAttitude", "MomentsOfInertia", "CentreOfMass",
                "CentreOfVolume", "DragArea", "DragAreaMoment", "DragForceCoefficient",
                "DragMomentCoefficient", "HydrodynamicInertia", "AddedMassCoefficient",
                "AddedInertiaCoefficient", "UnitDampingForce", "UnitDampingMoment"):
        assert arch[key] == pytest.approx(native[key], abs=1e-9), key
    for key in ("Mass", "Volume", "Height", "LumpedBuoySlamArea",
                "LumpedBuoySlamForceDataEntry", "LumpedBuoySlamForceDataExit",
                "SeabedFrictionCoefficient"):
        assert arch[key] == pytest.approx(native[key], abs=1e-12), key
    assert arch["DampingRelativeTo"] == native["DampingRelativeTo"] == "Fluid"
    for key in ("HydrodynamicMass", "FluidAccelerationForceCoefficient",
                "TotalContactArea", "GlobalAppliedLoads", "LocalAppliedLoads"):
        assert arch[key] == native[key], key


def test_line_dimensions_mass_stiffness_and_umb_axial_drag_equal_native():
    spec = ssa.to_modular_spec(BRIDGE)
    types = {lt["name"]: lt for lt in spec["riser"]["line_types"]}
    native = _native("05_line_types.yml", "LineTypes")
    umb, chain = native["Umb"], native['2" chain']
    got = types[ssa.UMBILICAL_LINE_TYPE]
    assert got["outer_diameter"] == pytest.approx(umb["OD"], abs=1e-12)
    assert got["mass_per_length"] == pytest.approx(umb["MassPerUnitLength"], rel=1e-12)
    assert got["bending_stiffness"] == pytest.approx(umb["EI"][0], rel=1e-12)
    assert got["axial_stiffness"] == pytest.approx(float(umb["EA"]), rel=1e-12)
    assert got["axial_drag_coefficient"] == pytest.approx(umb["Cd"][2], abs=1e-12)
    got = types[ssa.CHAIN_LINE_TYPE]
    assert got["outer_diameter"] == pytest.approx(chain["OD"], abs=1e-12)
    assert got["mass_per_length"] == pytest.approx(chain["MassPerUnitLength"], rel=1e-12)
    assert got["axial_stiffness"] == pytest.approx(float(chain["EA"]), rel=1e-12)


def test_chain_drag_per_metre_equals_native():
    """The chain's drag diameter is not its OD: Cd x D per metre is kept.

    Native normal: 2.6 x 0.05 m = 0.13 m; axial: 1.4 x 0.015915494309 m.
    The writer gives Cd on the OD, so Cd_OD = Cd x D_drag / OD.
    """
    chain = {lt["name"]: lt for lt in ssa.to_modular_spec(BRIDGE)["riser"]["line_types"]}[
        ssa.CHAIN_LINE_TYPE]
    native = _native("05_line_types.yml", "LineTypes")['2" chain']
    od = native["OD"]
    assert chain["drag_coefficient"] * od == pytest.approx(
        native["Cd"][0] * native["NormalDragLiftDiameter"], rel=1e-12)
    assert chain["axial_drag_coefficient"] * od == pytest.approx(
        native["Cd"][2] * native["AxialDragLiftDiameter"], rel=1e-12)
    assert chain["drag_coefficient"] == pytest.approx(2.6 * 0.05 / 0.0945, rel=1e-12)


def test_host_vessel_equals_native():
    vessel = ssa.to_modular_spec(BRIDGE)["riser"]["vessel"]
    native = _native("06_vessels.yml", "Vessels")["FPSO"]
    assert vessel["name"] == "FPSO"
    assert vessel["position"] == native["InitialPosition"]
    assert vessel["orientation"] == native["Orientation"] == [0, 0, 180]


def test_gaps_are_named():
    gaps = " ".join(ssa.MODULAR_BRIDGE_GAPS)
    for word in ("vessel type", "spline", "breaking load"):
        assert word in gaps
    # Written since #7296 (arch attitude, moment hydrodynamics, damping, slam and
    # seabed friction): no longer gaps.
    for word in ("initial attitude", "hydrodynamic inertia", "drag area moments",
                 "damping", "slam", "seabed contact", "DampingRelativeTo",
                 "HydrodynamicMass", "FluidAccelerationForceCoefficient", "applied-load",
                 "TotalContactArea"):
        assert word not in gaps


def test_arch_hydrodynamic_keys_follow_native_order(generated):
    """The emitted Arch keys appear in the native 08_buoys.yml order."""
    native = list(_native("08_buoys.yml", "6DBuoys")["Arch"])
    emitted = [k for k in generated["buoys"]["Arch"] if k in native]
    assert emitted == [k for k in native if k in emitted]
    assert native.index("DragAreaMoment") < native.index("HydrodynamicInertia")


def test_every_bridge_key_is_required():
    for key in ssa.BRIDGE_KEYS:
        with pytest.raises(ValueError, match="no value is defaulted"):
            ssa.to_modular_spec({k: v for k, v in BRIDGE.items() if k != key})
    with pytest.raises(ValueError, match="unknown"):
        ssa.to_modular_spec({**BRIDGE, "water_depth_m": 100})


@pytest.mark.parametrize("value", (-1.0, math.inf, math.nan, True, "1"))
def test_bad_bridge_numbers_are_refused(value):
    with pytest.raises(ValueError):
        ssa.to_modular_spec({**BRIDGE, "poisson_ratio": value})


def test_infinite_end_stiffness_in_the_typed_end():
    """``math.inf`` is the typed form of the catalogue's ``infinite``."""
    spec = ssa.to_modular_spec(BRIDGE)
    lower = next(line for line in spec["riser"]["lines"] if line["name"] == "Umb lower")
    assert lower["end_a"]["bending_stiffness"] == math.inf
    assert lower["end_b"]["bending_stiffness"] == math.inf


@pytest.mark.parametrize("key", ["Ca", "CompressionIsLimited", "OuterContactDiameter"])
def test_chain_properties_emitted_as_in_a02(generated, key):
    native = _native("05_line_types.yml", "LineTypes")['2" chain']
    got = generated["types"][ssa.CHAIN_LINE_TYPE][key]
    if key == "CompressionIsLimited":
        assert got == "Yes" and native[key] is True
    elif key == "OuterContactDiameter":
        assert got == pytest.approx(native[key])
    else:
        assert got == native[key]


@pytest.fixture
def configurations(monkeypatch):
    catalogue = ssa.load_umbilicals()
    monkeypatch.setattr(ssa, "load_umbilicals", lambda directory: catalogue)
    return catalogue["configurations"]


def test_nonzero_arch_contact_data_reaches_yaml(configurations, tmp_path):
    """Synthetic SI inputs distinguish the axes and the N to kN conversion."""
    for key in (ssa.UPPER, ssa.LOWER):
        configurations[key]["arch_buoy"]["hydrodynamics"].update(
            unit_damping_force_n_s_m=[1000, 2000, 3000],
            unit_damping_moment_n_m_s_rad=[4000, 5000, 6000],
            slam_area_m2=np.int64(7),
            slam_force_data_entry=0.5,
            slam_force_data_exit=0.25,
            seabed_friction_coefficient=0.3,
        )
    spec = ProjectInputSpec(**ssa.to_modular_spec(BRIDGE))
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    path = tmp_path / "includes" / "06_riser_buoys.yml"
    (arch,) = yaml.safe_load(path.read_text(encoding="utf-8"))["6DBuoys"]
    assert arch["UnitDampingForce"] == [1, 2, 3]
    assert arch["UnitDampingMoment"] == [4, 5, 6]
    assert arch["LumpedBuoySlamArea"] == 7
    assert arch["LumpedBuoySlamForceDataEntry"] == 0.5
    assert arch["LumpedBuoySlamForceDataExit"] == 0.25
    assert arch["SeabedFrictionCoefficient"] == 0.3


@pytest.mark.parametrize("field", ["water_depth_m", "seawater_density_kg_m3", "mass_kg"])
def test_conflicting_shared_inputs(configurations, field):
    row = configurations[ssa.LOWER]
    target = row["arch_buoy"] if field == "mass_kg" else row
    target[field] += 1000
    with pytest.raises(ValueError, match="different"):
        ssa.to_modular_spec(BRIDGE)


@pytest.mark.parametrize("group", ["bridles", "tethers"])
@pytest.mark.parametrize("duplicate", [False, True])
def test_incomplete_assembly(configurations, group, duplicate):
    for key in (ssa.UPPER, ssa.LOWER):
        rows = configurations[key]["arch_buoy"][group]
        if duplicate:
            rows[-1]["line"] = rows[0]["line"]
        else:
            rows.pop()
    with pytest.raises(ValueError, match="A02"):
        ssa.to_modular_spec(BRIDGE)


def test_effective_target_respects_section_limit():
    with pytest.raises(ValueError, match="50"):
        ssa.to_modular_spec(dict(BRIDGE, umbilical_segment_length_m=51))
    spec = ssa.to_modular_spec(dict(BRIDGE, umbilical_segment_length_m=50, chain_segment_length_m=51))
    ProjectInputSpec(**spec)  # All chain sections are shorter than 50 m.


def test_segment_and_friction_sources():
    lines = _native("07_lines.yml", "Lines")
    types = _native("05_line_types.yml", "LineTypes")
    targets = {name: [row[2] for row in lines[name][SEGMENTS_KEY]] for name in LINES}
    assert targets["Umb upper"] == [0.5, 2.5, 0.5]
    assert targets["Umb lower"] == [0.5, 2, 0.5]
    for name in LINES[2:]:
        assert targets[name] == ([5] if name.startswith("Tether") else [2.5])
    assert types['2" chain']["SeabedAxialFrictionCoefficient"] is None
    assert types["Umb"]["SeabedAxialFrictionCoefficient"] == 0.25
