"""F07 extraction and synthetic variants of its SI fields."""

from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.marine_ops.installation import lift_structure_cases as lift

PROFILE = "CurrentDepth, CurrentFactor, CurrentRotation"
INVALID_NUMBERS = (
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, None, 1 + 0j, "1x",
    timedelta(seconds=1), datetime.min, np.timedelta64(1, "s"), np.datetime64("NaT"),
)


@pytest.fixture
def source(monkeypatch):
    path = Path(__file__).parents[3] / (
        "docs/domains/orcaflex/examples/modular/F07/F07 Suction anchor lowering"
    )
    data = {k: lift._include(path, k)
            for k in ("01_general.yml", "03_environment.yml", "08_buoys.yml")}
    monkeypatch.setattr(lift, "_include", lambda _, k: data[k])
    return data["08_buoys.yml"]["6DBuoys"], data["03_environment.yml"]["Environment"]


def test_current_rotation(source):
    _, env = source
    env["RefCurrentDirection"] = 10
    profile = [[0, 1, 0], [100, 1, 90]]
    env["CurrentDepth, CurrentFactor, CurrentRotation"] = profile
    with pytest.raises(ValueError, match="uniform"):
        lift.extract_row(".", "Suction anchor")
    profile[0][2] = 90
    row = lift.extract_row(".", "Suction anchor")
    assert row["source_environment"]["current"]["direction_deg"] == 100


def test_current_scale_and_rotation(source):
    _, env = source
    env.update(RefCurrentSpeed=np.int32(3), HorizontalCurrentFactor=0.5,
               RefCurrentDirection=np.int32(10))
    env[PROFILE] = [[0, 1, np.int32(90)], [100, 1, 90]]
    current = lift.extract_row(".", "Suction anchor")["source_environment"]["current"]
    assert current == {"profile": "uniform", "speed_m_s": 1.5, "direction_deg": 100}


@pytest.mark.parametrize("field", ["RefCurrentSpeed", "RefCurrentDirection", "HorizontalCurrentFactor", "Density"])
def test_environment_scalars_must_be_real(source, field):
    _, env = source
    for bad in INVALID_NUMBERS:
        env[field] = bad
        with pytest.raises((TypeError, ValueError), match=field):
            lift.extract_row(".", "Suction anchor")


def test_current_scale_defaults_only_when_omitted(source):
    _, env = source
    env.pop("HorizontalCurrentFactor")
    row = lift.extract_row(".", "Suction anchor")
    assert row["source_environment"]["current"]["speed_m_s"] == 1
    env["HorizontalCurrentFactor"] = 0
    row = lift.extract_row(".", "Suction anchor")
    assert row["source_environment"]["current"]["speed_m_s"] == 0


def test_only_orcaflex_default_means_unit_scale(tmp_path):
    includes = tmp_path / "includes"
    includes.mkdir()
    env = includes / "03_environment.yml"
    for token, expected in (("~", 1), ("null", None), ("0", 0)):
        env.write_text(f"Environment:\n  HorizontalCurrentFactor: {token}\n", encoding="utf-8")
        data = lift._include(tmp_path, env.name)
        assert data["Environment"]["HorizontalCurrentFactor"] == expected


def test_current_profile_requires_complete_finite_rows(source):
    _, env = source
    for column in range(3):
        for bad in INVALID_NUMBERS:
            env[PROFILE] = [[0, 1, 0], [100, 1, 0]]
            env[PROFILE][1][column] = bad
            with pytest.raises(ValueError, match="current profile"):
                lift.extract_row(".", "Suction anchor")
    for profile in ([], [[0, 1], [100, 1]], [[0, 1, None], [100, 1, None]], [[0, 0.5, 0]]):
        env[PROFILE] = profile
        with pytest.raises(ValueError, match="current profile"):
            lift.extract_row(".", "Suction anchor")


def test_buoy_and_wave_numbers_checked_before_conversion(source):
    buoys, env = source
    parent = next(b for b in buoys if b["Name"] == "Suction anchor")
    child = next(b for b in buoys if b["Connection"] == "Suction anchor")
    for record, field in (
        (parent, "CentreOfMass"), (parent, "InitialAttitude"), (parent, "MomentsOfInertia"),
        (child, "InitialPosition"), (child, "DragArea"), (child, "DragForceCoefficient"),
        (child, "Height"), (child, "LumpedBuoySlamArea"), (env["WaveTrains"][0], "WaveDirection"),
    ):
        original = record[field]
        for bad in INVALID_NUMBERS:
            record[field] = [0, bad, 0] if isinstance(original, list) else bad
            with pytest.raises((TypeError, ValueError), match=field):
                lift.extract_row(".", "Suction anchor")
        record[field] = original


def test_lumped_volume_and_wave_fields_refuse_booleans(source):
    buoys, env = source
    buoy = next(b for b in buoys if b["Connection"] == "Suction anchor")
    buoy["Mass"] = 1
    wave = dict(WaveType="Dean stream", WaveDirection=0, WaveHeight=0, WavePeriod=10)
    env["WaveTrains"] = [wave]
    for record, field in ((buoy, "Volume"), (wave, "WaveHeight"), (wave, "WavePeriod")):
        original = record[field]
        record[field] = True
        with pytest.raises(TypeError, match=field):
            lift.extract_row(".", buoy["Name"])
        record[field] = original


def test_component_train_needs_three_finite_columns(source):
    _, env = source
    wave = env["WaveTrains"][0]
    key = next(k for k in wave if k.startswith("WaveUserSpecifiedComponentPeriod,"))
    for rows in ([], [[5, 1]], [[5, 1, np.nan]], [[5, True, 0]], [[0, 1, 0]], [[5, -1, 0]]):
        wave[key] = rows
        with pytest.raises(ValueError, match="wave components"):
            lift.extract_row(".", "Suction anchor")


@pytest.mark.parametrize("field", ["HydrodynamicMass", "FluidAccelerationForceCoefficient"])
def test_child_defaults(source, field):
    buoys, _ = source
    child = next(b for b in buoys if b["Connection"] == "Suction anchor")
    child.update(Volume=1, AddedMassCoefficient=[1]*3)
    child[field] = [None]*3
    row = lift.extract_row(".", "Suction anchor")["child_buoys"][0]
    if field == "HydrodynamicMass":
        assert row["hydrodynamic_mass_kg"] == [1025]*3
    else:
        assert row["fluid_acceleration_force_coefficient"] == [2]*3


def test_no_axial_area(source):
    buoys, _ = source
    parent = next(b for b in buoys if b["Name"] == "Suction anchor")
    for cylinder in parent["Cylinders"]:
        cylinder["CylinderAxialDragArea"] = 0
    row = lift.extract_row(".", "Suction anchor")
    assert lift.drag_force_n(row, [0, 0, 2])[2] == 0


def test_boolean_mass(source):
    buoys, _ = source
    next(b for b in buoys if b["Name"] == "Suction anchor")["Mass"] = True
    with pytest.raises((TypeError, ValueError), match="Mass"):
        lift.extract_row(".", "Suction anchor")
