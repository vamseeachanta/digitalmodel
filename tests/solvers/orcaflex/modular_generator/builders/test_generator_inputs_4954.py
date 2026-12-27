"""Inputs the modular generator accepted and dropped (#4954)."""

import pytest

from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.environment_builder import (
    EnvironmentBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.builders.linetype_builder import (
    LineTypeBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import (
    CampaignMatrix,
    SoilVariation,
    _apply_overrides,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import RiserLine


def spec(friction=None, **environment):
    seabed = {"stiffness": {"normal": 100, "shear": 50}}
    if friction is not None:
        seabed["friction_coefficient"] = friction
    return ProjectInputSpec(**{
        "metadata": {"name": "t", "description": "t", "structure": "pipeline",
                     "operation": "installation", "project": "T"},
        "environment": {"water": {"depth": 100}, "seabed": seabed, **environment},
        "pipeline": {
            "name": "p", "material": "X65",
            "dimensions": {"outer_diameter": 0.3, "wall_thickness": 0.015},
            "coatings": {"corrosion": {"thickness": 0.003, "density": 1.1}},
            "segments": [{"type": "bare", "length": 1000, "segment_length": 5}],
        },
    })


def environment(**fields):
    return EnvironmentBuilder(spec(**fields), BuilderContext()).build()["Environment"]


def pipe_friction(model):
    line_types = LineTypeBuilder(model, BuilderContext()).build()["LineTypes"]
    return {lt["SeabedLateralFrictionCoefficient"] for lt in line_types}


@pytest.mark.parametrize("friction, written", [(None, 0.5), (0.3, 0.3), (0.0, 0.0), (1.1, 1.1)])
def test_pipeline_friction_comes_from_the_seabed_input(friction, written):
    assert pipe_friction(spec(friction)) == {written}


def test_campaign_soil_sweep_changes_the_pipeline_friction():
    soils = [
        SoilVariation(name=name, stiffness={"normal": 100, "shear": 50}, friction_coefficient=mu)
        for name, mu in (("clay", 0.2), ("sand", 0.7))
    ]
    matrix = CampaignMatrix(soils=soils)
    written = [
        pipe_friction(_apply_overrides(spec(), {"soil": soil.name}, matrix)) for soil in soils
    ]
    assert written == [{0.2}, {0.7}]


POWER_LAW = {"VerticalCurrentVariationMethod": "Power law", "CurrentExponent": 7}


@pytest.mark.parametrize(
    "current, raw, surface",
    [
        ({"speed": 1.2}, {}, 1.2),
        ({"speed": 1.2}, {"CurrentSpeedAtSurface": 0.5}, 1.2),
        ({}, {"CurrentSpeedAtSurface": 0.5}, 0.5),
        ({"speed": 0}, {"CurrentSpeedAtSurface": 0.5}, 0),
        ({"speed": 0}, {}, 0),
    ],
)
def test_power_law_current_keeps_the_surface_speed(current, raw, surface):
    env = environment(current=current, raw_properties={**POWER_LAW, **raw})
    assert env["CurrentSpeedAtSurface"] == surface
    assert "RefCurrentSpeed" not in env


@pytest.mark.parametrize(
    "name, native, keys",
    [
        ("torsethaugen", "Torsethaugen", ("WaveHs", "WaveTz")),
        ("Jonswap", "JONSWAP", ("WaveHs", "WaveTz")),
        ("pierson moskowitz", "Pierson-Moskowitz", ("WaveHs", "WaveTz")),
        ("Dean_Stream", "Dean stream", ("WaveHeight", "WavePeriod")),
        ("stokes' 5th", "Stokes' 5th", ("WaveHeight", "WavePeriod")),
    ],
)
def test_wave_type_spelling_does_not_lose_height_and_period(name, native, keys):
    period_key = "tz" if keys[1] == "WaveTz" else "period"
    (train,) = environment(waves={"type": name, "height": 4, period_key: 9})["WaveTrains"]
    assert train["WaveType"] == native
    assert [train[key] for key in keys] == [4, 9]


def test_ochi_hubble_uses_significant_height_only():
    (train,) = environment(waves={"type": "OCHI-HUBBLE", "height": 4})["WaveTrains"]
    assert train["WaveType"] == "Ochi-Hubble" and train["WaveHs"] == 4
    assert not {"WaveTp", "WaveTz", "WavePeriod"} & train.keys()


def test_height_that_would_be_dropped_is_refused():
    waves = {"type": "torsethaugn", "height": 4, "period": 9}
    with pytest.raises(ValueError, match="torsethaugn"):
        environment(waves=waves)
    raw = {"WaveTrains": [{"Name": "W", "WaveType": "User specified components"}]}
    (train,) = environment(
        waves={"type": "User specified components", "height": 0}, raw_properties=raw
    )["WaveTrains"]
    assert train["WaveType"] == "User specified components"


def test_clumps_must_lie_on_the_line():
    def line(end):
        return RiserLine(**{
            "name": "L",
            "end_a": {"type": "vessel", "name": "V", "position": [0, 0, -5]},
            "end_b": {"type": "anchor", "position": [100, 0, 0]},
            "sections": [{"line_type": "lt", "length": 150, "segment_length": 5}],
            "clump_attachments": {"clump_type": "c", "start_arc_length": 10,
                                  "end_arc_length": end, "spacing": 10},
        })

    assert line(150).clump_attachments.end_arc_length == 150
    with pytest.raises(ValueError, match="beyond the line length 150"):
        line(151)
