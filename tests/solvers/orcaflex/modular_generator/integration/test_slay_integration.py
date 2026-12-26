"""Test equipment coupling on the public SB-SA serialization example (#498)."""
from pathlib import Path

import pytest

from digitalmodel.solvers.orcaflex.modular_generator import (
    ModelValidationError,
    ModularModelGenerator,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.equipment import StingerRoller
from scripts.semantic_validate import load_modular

SLAY = (Path(__file__).resolve().parents[5]
        / "docs/domains/orcaflex/pipeline/installation/s-lay/SB-SA/spec.yml")


def test_slay_over_capacity_cannot_publish(tmp_path):
    with pytest.raises(ModelValidationError, match="tensioner_capacity"):
        ModularModelGenerator(SLAY).generate(tmp_path / "invalid")
    assert not (tmp_path / "invalid/master.yml").exists()


def test_slay_roller_and_tensioner_share_pipeline(tmp_path):
    generator = ModularModelGenerator(SLAY)
    equipment = generator.spec.equipment
    # Boundary probe at the input capacity, with a roller at the stinger origin.
    equipment.tensioner.tension_value = equipment.tensioner.capacity_kn
    equipment.stinger.rollers = [StingerRoller(arc_length=0)]
    generator.generate(tmp_path / "model")
    model = load_modular(tmp_path / "model")
    vessel, = model["Vessels"]
    pipe, = model["Lines"]
    winch, = model["Winches"]
    assert vessel["VesselType"] == model["VesselTypes"][0]["Name"]
    assert vessel["SupportedLine"] == [pipe["Name"]]
    roller, = vessel["Supports"]
    assert roller["SupportType"] in {s["Name"] for s in model["SupportTypes"]}
    assert roller["SupportPosition"] == [-30, 0, 7]
    ends = next(v for k, v in pipe.items() if k.startswith("Connection,"))
    assert ends[0][:4] == ["Free", -30, 0, 7]
    points = next(v for k, v in winch.items() if k.startswith("Connection,"))
    assert points == [[vessel["Name"], -20, 0, 7], [pipe["Name"], 0, 0, 0, "End A"]]
    assert winch["StageMode, StageValue"] == [["Specified tension", 490]] * 3
