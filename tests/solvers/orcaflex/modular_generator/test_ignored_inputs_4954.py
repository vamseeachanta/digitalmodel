"""Inputs the modular generator accepted without effect are used or refused (#4954).

Small synthetic and committed specs, the builders and the generator only; no
OrcaFlex licence. Hand-worked values are stated in each test.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.modular_generator import (
    ModelValidationError,
    ModularModelGenerator,
)
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.lines_builder import LinesBuilder
from digitalmodel.solvers.orcaflex.modular_generator.builders.vessel_type_builder import (
    VesselTypeBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.extractor import MonolithicExtractor
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.equipment import (
    Stinger,
    Tensioner,
    Vessel,
    VesselProperties,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.simulation import Simulation

ROOT = Path(__file__).resolve().parents[4]
SB_SA = ROOT / "docs/domains/orcaflex/pipeline/installation/s-lay/SB-SA/spec.yml"


def _sb_sa(tension: float = 400.0) -> dict:
    """The committed SB-SA spec with a tension below its 490 kN capacity."""
    data = yaml.safe_load(SB_SA.read_text(encoding="utf-8"))
    data["equipment"]["tensioner"]["tension_value"] = tension
    return data


def _end_b(data: dict) -> list:
    spec = ProjectInputSpec(**data)
    return LinesBuilder(spec, BuilderContext())._slay_endpoints()[1]


# ------------------------------------------------------------ weight coatings
def test_unused_weight_coating_does_not_move_the_slay_seed():
    """Main summed every listed coating: an unused CWC120 moved End B 3.35 m.

    Hand value of the End B contact radius: OD/2 + corrosion + CWC40 =
    0.2731/2 + 0.005 + 0.040 = 0.18155 m. On main the extra 0.12 m coating made
    it 0.30155 m and moved End B x from -1026.930 m to -1023.580 m. End B
    height is emitted raised to the next whole millimetre, 0.182 m (#2625).
    """
    base = _end_b(_sb_sa())
    with_unused = _sb_sa()
    with_unused["pipeline"]["coatings"]["weight"].append(
        {"name": "CWC120", "thickness": 0.12, "density": 3.04}
    )
    assert _end_b(with_unused) == base
    assert base[3] == math.ceil((0.2731 / 2 + 0.005 + 0.040) * 1000) / 1000 == 0.182
    assert base[1] == pytest.approx(-1026.930, abs=1e-3)


def test_slay_seed_refuses_segments_with_different_coatings():
    data = _sb_sa()
    data["pipeline"]["coatings"]["weight"].append(
        {"name": "CWC120", "thickness": 0.12, "density": 3.04}
    )
    data["pipeline"]["segments"] = [
        {"type": "X60+coating+CWC40", "length": 500, "segment_length": 2.0},
        {"type": "X60+coating+CWC120", "length": 500, "segment_length": 2.0},
    ]
    with pytest.raises(ValueError, match="S-lay seed requires uniform segment coatings"):
        _end_b(data)


# ---------------------------------------------------------- tensioner capacity
@pytest.mark.parametrize("tension, capacity, status, utilisation", [
    (400.0, 490.0, "PASS", 400 / 490),
    (490.0, 490.0, "PASS", 1.0),
    (585.4, 490.0, "FAIL", 585.4 / 490),  # 1.19469
    (585.4, None, "NOT_EVALUATED", None),
])
def test_tensioner_capacity_check(tension, capacity, status, utilisation):
    check = Tensioner(capacity_kn=capacity, tension_value=tension).capacity_check()
    assert check["status"] == status
    assert check["utilisation"] == (None if utilisation is None else pytest.approx(utilisation))


def test_tension_above_capacity_blocks_publication(tmp_path):
    """SB-SA applies 585.4 kN to a 490 kN tensioner: utilisation 1.195, a failure."""
    generator = ModularModelGenerator.from_spec(ProjectInputSpec(**_sb_sa(585.4)))
    with pytest.raises(ModelValidationError, match=r"585.4 kN exceeds tensioner capacity 490.0 kN \(utilisation 1.195\)"):
        generator.generate(tmp_path / "out")
    assert not (tmp_path / "out").exists()


def test_missing_capacity_is_reported_not_evaluated(tmp_path, caplog):
    data = _sb_sa(585.4)
    del data["equipment"]["tensioner"]["capacity_kn"]
    generator = ModularModelGenerator.from_spec(ProjectInputSpec(**data))
    findings = generator._spec_check_findings()
    assert [(f.level, f.category) for f in findings] == [("warning", "tensioner_capacity")]
    assert "not evaluated" in findings[0].message
    generator.generate(tmp_path / "out")
    assert (tmp_path / "out" / "master.yml").exists()


# ------------------------------------------------------------ solver controls
@pytest.mark.parametrize("field, value", [("inner_time_step", 0.05), ("implicit_constant", 0.5)])
def test_unwritten_solver_controls_are_refused(field, value):
    with pytest.raises(ValidationError, match=field):
        Simulation(time_step=0.1, **{field: value})


# --------------------------------------------------------- vessel and stinger
PROPS = {"loa": 130, "beam": 28, "draft": 4, "cog": [68.6, 0.0, 9.6],
         "gyration_radii": [10.3, 37.8, 37.8]}


@pytest.mark.parametrize("field, value", [("depth", 9.5), ("gmt", 14.7), ("rao_reference", "a.rao")])
def test_unwritten_vessel_properties_are_refused(field, value):
    with pytest.raises(ValidationError, match=field):
        VesselProperties(**PROPS, **{field: value})


def test_vessel_mooring_is_refused():
    with pytest.raises(ValidationError, match="vessel mooring"):
        Vessel(name="V", properties=PROPS, mooring={"drums": 8})


def test_cog_is_written_as_the_draught_centre_of_mass():
    """CentreOfMass = cog = [68.6, 0, 9.6] m; main wrote [0, 0, 0].

    The inertia is unchanged: Ixx = displacement * 10.3**2 with displacement
    130 * 28 * 4 * 0.7 * 1.025 = 10446.8 te, so Ixx = 1 108 301 te.m2.
    """
    spec = ProjectInputSpec(**_sb_sa())
    draught = VesselTypeBuilder(spec, BuilderContext()).build()["VesselTypes"][0]["Draughts"][0]
    assert draught["CentreOfMass"] == [68.6, 0.0, 9.6]
    tensor = draught["MomentOfInertiaTensorX, MomentOfInertiaTensorY, MomentOfInertiaTensorZ"]
    assert tensor[0][0] == pytest.approx(130 * 28 * 4 * 0.7 * 1.025 * 10.3**2)
    assert tensor[0][0] == pytest.approx(1_108_301, rel=1e-6)


def test_stinger_section_bend_radius_must_equal_the_stinger_radius():
    Stinger(radius=150, sections=[{"length": 40, "bend_radius": 150}])
    Stinger(radius=150, sections=[{"length": 40}])
    with pytest.raises(ValidationError, match="bend_radius 120"):
        Stinger(radius=150, sections=[{"length": 40, "bend_radius": 120}])


def test_stinger_origin_orientation_other_than_the_default_is_refused():
    Stinger(radius=150, origin_orientation=[180, 0, 0])
    with pytest.raises(ValidationError, match="origin_orientation"):
        Stinger(radius=150, origin_orientation=[180, 0, 10])


# --------------------------------------------------------- extractor depth
def test_extractor_refuses_a_model_without_water_depth(tmp_path):
    path = tmp_path / "model.yml"
    path.write_text("Environment:\n  Density: 1.025\n", encoding="utf-8")
    with pytest.raises(ValueError, match="water depth is not established"):
        MonolithicExtractor(path)._extract_environment()
    path.write_text("Environment:\n  SeabedOriginDepth: 250\n", encoding="utf-8")
    assert MonolithicExtractor(path)._extract_environment()["water"]["depth"] == 250


# ----------------------------------------------------------- vessel router
def test_unused_vessel_router_is_removed():
    package = ROOT / "src/digitalmodel/solvers/orcaflex/modular_generator/routers"
    assert not (package / "vessel_router.py").exists()
    assert sorted(p.name for p in package.glob("*_router.py")) == [
        "base_router.py", "fowt_router.py", "mooring_router.py",
    ]
