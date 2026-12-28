"""Offline native-to-typed checks against Orcina environment data conventions."""

import math
from argparse import Namespace
from datetime import datetime, timedelta

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import cli
from digitalmodel.solvers.orcaflex.yaml_utils import model_direction
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.environment_builder import EnvironmentBuilder
from digitalmodel.solvers.orcaflex.modular_generator.builders.generic_builder import GenericModelBuilder
from digitalmodel.solvers.orcaflex.modular_generator.extractor import MonolithicExtractor
from digitalmodel.solvers.orcaflex.modular_generator.post_validator import PostGenerationValidator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.generic import GenericLineType

PROFILE = "CurrentDepth, CurrentFactor, CurrentRotation"


def extract(tmp_path, environment, general=None, extra=""):
    source = tmp_path / "case.yml"
    model = {"General": general or {}, "Environment": {"WaterDepth": 100, **environment},
             "LineTypes": [{"Name": "Pipe", "Category": "General"}]}
    source.write_text(yaml.safe_dump(model) + extra)
    return MonolithicExtractor(source).extract()


def build(data):
    return EnvironmentBuilder(ProjectInputSpec(**data), BuilderContext()).build()["Environment"]


def test_multi_document_property_override(tmp_path):
    data = extract(tmp_path, {"RefCurrentSpeed": 2, "RefCurrentDirection": 45},
                   extra="---\nEnvironment: {WaterDepth: 110}\n")
    env = build(data)
    assert (env["WaterDepth"], env["RefCurrentSpeed"], env["RefCurrentDirection"]) == (110, 2, 45)


def test_reordered_profile(tmp_path):
    env = build(extract(tmp_path, {"RefCurrentSpeed": 2, "RefCurrentDirection": 0,
        "CurrentDepth, CurrentRotation, CurrentFactor": [[0, 0, 1], [100, 90, 0.25]]}))
    depth, factor, rotation = env[PROFILE][-1]
    assert (depth, env["RefCurrentSpeed"] * factor, rotation) == (100, 0.5, 90)


def test_power_law_endpoints(tmp_path):
    env = build(extract(tmp_path, {"CurrentMethod": "Power law", "CurrentSpeedAtSurface": 1.2,
        "CurrentSpeedAtSeabed": 0.8, "CurrentExponent": 7, "RefCurrentDirection": 180}))
    assert env["VerticalCurrentVariationMethod"] == "Power law"
    assert (env["CurrentSpeedAtSurface"], env["CurrentSpeedAtSeabed"]) == (1.2, 0.8)
    assert env["RefCurrentDirection"] == 180


def test_multiple_currents_refused(tmp_path):
    with pytest.raises(ValueError, match="current"):
        extract(tmp_path, {"MultipleCurrentDataCanBeDefined": "Yes", "SelectedCurrent": "Ebb",
                           "RefCurrentDirection": 180}, extra="""---
Environment: {WaterDepth: 100, SelectedCurrent: Flow, RefCurrentDirection: 0, ActiveCurrent: Ebb}
""")


def test_us_depth_label(tmp_path, capsys):
    path = tmp_path / "spec.yml"
    path.write_text(yaml.safe_dump(extract(tmp_path, {}, {"UnitsSystem": "US"})))
    assert cli.cmd_validate(Namespace(input=path)) == 0
    assert "100.0 ft" in capsys.readouterr().out


def test_malformed_wave_train_refused(tmp_path):
    with pytest.raises(ValueError, match="WaveTrains"):
        extract(tmp_path, {"WaveTrains": {"WaveType": "Airy", "WaveHeight": 3, "WavePeriod": 10}})


@pytest.mark.parametrize("section,field,value", [
    ("simulation", "stages", [8, float("nan")]),
    ("simulation", "time_step", True),
    ("environment", "current", {"speed": 1, "direction": float("nan")}),
    ("environment", "current", {"profile": [[0, float("nan")]]}),
    ("environment", "waves", {"direction": float("nan")}),
    ("environment", "wind", {"speed": True}),
])
def test_invalid_inputs_fail_validation(tmp_path, section, field, value):
    data = extract(tmp_path, {})
    data[section][field] = value
    spec = tmp_path / "spec.yml"
    spec.write_text(yaml.safe_dump(data))
    assert cli.cmd_validate(Namespace(input=spec)) == 1


def test_boolean_native_depth_refused(tmp_path):
    with pytest.raises(ValueError, match="depth"):
        extract(tmp_path, {"WaterDepth": True})


def test_north_bearings_and_inverse(tmp_path):
    # Orcina, Direction conventions. Bearings run clockwise from model North.
    data = extract(tmp_path, {"WaveTrains": [{"WaveType": "Airy", "WaveDirection": 25}],
        "RefCurrentDirection": 25, "WindDirection": 25}, {"NorthDirection": 90})
    env = data["environment"]
    for source in (env["waves"]["trains"][0], env["current"], env["wind"]):
        assert source["direction"] == 65
    for bearing, azimuth in [(65, 25), (0, 90), (120, 330)]:
        for source in (env["waves"]["trains"][0], env["current"], env["wind"]):
            source["direction"] = bearing
        native = build(data)
        assert native["WaveTrains"][0]["WaveDirection"] == azimuth
        assert native["RefCurrentDirection"] == native["WindDirection"] == azimuth


def test_explicit_zero_overrides_raw_power_law(tmp_path):
    data = extract(tmp_path, {"VerticalCurrentVariationMethod": "Power law",
                            "CurrentSpeedAtSurface": 2, "CurrentSpeedAtSeabed": 0})
    data["environment"]["current"] = {}
    assert build(data)["CurrentSpeedAtSurface"] == 2
    data["environment"]["current"]["speed"] = 0
    assert build(data)["CurrentSpeedAtSurface"] == 0


def test_factor_edit_keeps_rotation_at_depth(tmp_path):
    data = extract(tmp_path, {"RefCurrentSpeed": 1, PROFILE: [[0, 1, 0], [50, 0.7, 90]]})
    data["environment"]["current"]["profile"][-1][1] = 0.8
    assert build(data)[PROFILE][-1] == [50, 0.8, 90]


def test_automatic_ochi_hubble(tmp_path):
    data = extract(tmp_path, {"WaveTrains": [{"WaveType": "Ochi-Hubble", "WaveHs": 4}]})
    train = build(data)["WaveTrains"][0]
    assert train["WaveHs"] == 4 and not {"WaveTz", "WaveTp"} & train.keys()
    data["environment"]["waves"]["trains"][0]["tz"] = 8
    with pytest.raises(ValueError, match="Ochi-Hubble"):
        build(data)


@pytest.mark.parametrize("od,bore", [(0.3, 0.4), (-0.3, 0.2), (0.3, 0.3)])
def test_homogeneous_pipe_validates_final_diameters(od, bore):
    pipe = GenericLineType(name="Pipe", category="Homogeneous pipe", inner_diameter=bore,
                           properties={"OD": od, "ID": 0.1})
    with pytest.raises(ValueError, match="ID"):
        GenericModelBuilder._merge_object(pipe)


def test_compound_link_targets():
    files = {"model.yml": {"Vessels": [{"Name": "V"}], "Lines": [{"Name": "L"}],
             "Links": [{"Name": "Tether", "ConnectionX, Connection, ConnectionY, ConnectionZ":
                        [[0, "Ghost", 0, 0], [0, "L", 0, 0]]}]}}
    errors = PostGenerationValidator().validate_data(files)
    assert len(errors) == 1 and "Ghost" in errors[0].message and errors[0].level == "error"


def test_later_document_depth_alias_wins(tmp_path):
    # Orcina, Text data files: the file is read in order into one model.
    data = extract(tmp_path, {"RefCurrentSpeed": 2},
                   extra="---\nEnvironment: {SeabedOriginDepth: 250}\n")
    assert data["environment"]["water"]["depth"] == 250
    assert "WaterDepth" not in data["environment"]["raw_properties"]


def test_later_document_reordered_profile_wins(tmp_path):
    data = extract(tmp_path, {"RefCurrentSpeed": 1, PROFILE: [[0, 1, 0], [100, 1, 0]]},
                   extra="---\nEnvironment:\n  CurrentDepth, CurrentRotation, CurrentFactor: "
                         "[[0, 30, 1], [100, 30, 0.5]]\n")
    assert build(data)[PROFILE] == [[0, 1, 30], [100, 0.5, 30]]


@pytest.mark.parametrize("general,azimuth", [({"NorthDirection": 0}, 270), ({}, 90)])
def test_declared_zero_north_is_a_reference(tmp_path, general, azimuth):
    data = extract(tmp_path, {"WaveTrains": [{"WaveType": "Airy", "WaveDirection": 25}],
        "RefCurrentDirection": 25, "WindDirection": 25}, general)
    env = data["environment"]
    for source in (env["waves"]["trains"][0], env["current"], env["wind"]):
        source["direction"] = 90
    native = build(data)
    assert native["WaveTrains"][0]["WaveDirection"] == azimuth
    assert native["RefCurrentDirection"] == native["WindDirection"] == azimuth


def test_zero_surface_below_seabed_speed_refused(tmp_path):
    # Orcina, Variation scheme current data: seabed speed cannot exceed surface speed.
    data = extract(tmp_path, {"CurrentMethod": "Power law", "CurrentSpeedAtSurface": 1.2,
        "CurrentSpeedAtSeabed": 0.8, "CurrentExponent": 7})
    data["environment"]["current"]["speed"] = 0
    with pytest.raises(ValueError, match="seabed speed 0.8"):
        build(data)


def test_repeated_depth_keeps_each_rotation(tmp_path):
    rows = [[0, 1, 45], [50, 1, 45], [50, 0.5, 135], [100, 0.5, 135]]
    assert build(extract(tmp_path, {"RefCurrentSpeed": 1, PROFILE: rows}))[PROFILE] == rows


@pytest.mark.parametrize("before,after", [(180, 0), (45, 135)])
def test_repeated_depth_deletion_keeps_survivor(tmp_path, before, after):
    """Orcina, Variation scheme current data. Factor scales speed only."""
    rows = [[0, 1, before], [50, 1, before], [50, 0.5, after], [100, 0.5, after]]
    data = extract(tmp_path, {"RefCurrentSpeed": 2, "RefCurrentDirection": 0, PROFILE: rows})
    del data["environment"]["current"]["profile"][1]
    env = build(data)
    assert env[PROFILE] == [rows[0], rows[2], rows[3]]
    depth, factor, rotation = env[PROFILE][1]
    assert (depth, env["RefCurrentSpeed"] * factor, env["RefCurrentDirection"] + rotation) == (
        50, 1, after)


def test_repeated_depth_deletion_with_identical_factors_is_ambiguous(tmp_path):
    rows = [[0, 1, 180], [50, 1, 180], [50, 1, 0], [100, 0.5, 0]]
    data = extract(tmp_path, {"RefCurrentSpeed": 2, PROFILE: rows})
    del data["environment"]["current"]["profile"][1]
    with pytest.raises(ValueError, match="ambiguous"):
        build(data)


def test_edit_away_from_repeated_depth_preserves_both_rotations(tmp_path):
    rows = [[0, 1, 0], [50, 1, 45], [50, 0.5, 135], [100, 0.5, 0]]
    data = extract(tmp_path, {"RefCurrentSpeed": 2, PROFILE: rows})
    data["environment"]["current"]["profile"][-1][1] = 0.25
    assert build(data)[PROFILE] == [*rows[:3], [100, 0.25, 0]]


def test_current_profile_missing_entire_factor_column(tmp_path):
    with pytest.raises(ValueError, match="CurrentFactor"):
        extract(tmp_path, {"RefCurrentSpeed": 2, "CurrentDepth, CurrentRotation": [[0, 0], [50, 90]]})


@pytest.mark.parametrize("depth", [0, 100])
def test_single_rotated_level_keeps_direction_at_both_ends(tmp_path, depth):
    data = extract(tmp_path, {"RefCurrentSpeed": 2, PROFILE: [[depth, 0.5, 135]]})
    assert build(data)[PROFILE] == [[0, 0.5, 135], [100, 0.5, 135]]


def test_current_extraction_refuses_null_direction(tmp_path):
    with pytest.raises((TypeError, ValueError), match="RefCurrentDirection"):
        extract(tmp_path, {"RefCurrentSpeed": 1, "RefCurrentDirection": None})


@pytest.mark.parametrize("field", ["RefCurrentSpeed", "RefCurrentDirection", PROFILE])
def test_current_extraction_refuses_nonfinite_measurements(tmp_path, field):
    env = {"RefCurrentSpeed": 1, field: [[0, 1, math.nan]] if field == PROFILE else math.nan}
    with pytest.raises(ValueError, match="Current"):
        extract(tmp_path, env)


@pytest.mark.parametrize("raw,column", [(True, 0), (True, 1), (True, 2), (False, 0), (False, 1)])
def test_current_profile_cell_domain(tmp_path, raw, column):
    data = extract(tmp_path, {"RefCurrentSpeed": 2, PROFILE: [[0, 1, 0], [50, 1, -90]]})
    spec = ProjectInputSpec(**data)
    builder = EnvironmentBuilder(spec, BuilderContext())
    env = spec.environment
    row = (env.raw_properties[PROFILE] if raw else env.current.profile)[1]
    row[column] = np.int32(row[column])
    assert builder.build()["Environment"][PROFILE][1] == [50, 1, -90]
    invalid = [True, np.bool_(True), np.ma.masked, math.nan, math.inf, None, 1j, "bad", "1",
               np.timedelta64(1, "s"), np.datetime64("2026-01-01"), datetime(2026, 1, 1), timedelta(1)]
    if column != 2:
        invalid.append(-1)
    for bad in invalid:
        row[column] = bad
        with pytest.raises((TypeError, ValueError)):
            builder.build()


def test_moved_repeated_depth_refused(tmp_path):
    data = extract(tmp_path, {"RefCurrentSpeed": 1,
                              PROFILE: [[0, 1, 45], [50, 1, 45], [50, 0.5, 135], [100, 0.5, 135]]})
    del data["environment"]["current"]["profile"][0]
    with pytest.raises(ValueError, match="ambiguous"):
        build(data)


@pytest.mark.parametrize("bad", [True, np.bool_(True), None, math.nan, "east", 1j,
                                 np.timedelta64(5, "s"), datetime(2026, 1, 1), timedelta(1)])
def test_model_direction_domain(bad):
    for direction, north in [(bad, 90), (90, bad)]:
        if north is None:
            assert model_direction(direction, north) is direction
            continue
        with pytest.raises((TypeError, ValueError)):
            model_direction(direction, north)


def test_model_direction_numpy_integers():
    assert model_direction(np.int32(90), np.int64(0)) == 270
    assert model_direction(np.float32(25), 90) == 65


def campaign_env(data, sweeps=None, **axes):
    """Environment of the one run of a campaign with single-value axes."""
    from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import CampaignSpec

    sweeps = sweeps or {}
    campaign = CampaignSpec(base=ProjectInputSpec(**data), campaign={
        "sweeps": [{"parameter": path, "values": [value], "alias": f"s{i}"}
                   for i, (path, value) in enumerate(sweeps.items())], **axes},
        output_naming="{base_name}" + "".join(f"_{{{name}}}" for name in [
            *(f"s{i}" for i in range(len(sweeps))), *(a[:-1] for a in axes)]))
    (_, run), = campaign.generate_run_specs()
    return run, EnvironmentBuilder(run, BuilderContext()).build()["Environment"]


def test_direction_sweep_keeps_raw_power_law_speed(tmp_path):
    """Sweeping the current direction leaves the native 2 m/s surface speed."""
    data = extract(tmp_path, {"VerticalCurrentVariationMethod": "Power law",
                              "CurrentSpeedAtSurface": 2, "CurrentSpeedAtSeabed": 0})
    data["environment"].pop("current", None)
    run, env = campaign_env(data, {"environment.current.direction": 45})
    assert "speed" not in run.environment.current.model_fields_set
    assert (env["CurrentSpeedAtSurface"], env["CurrentSpeedAtSeabed"]) == (2, 0)
    assert env["RefCurrentDirection"] == 45


def test_water_depth_axis_scales_raw_rotation_rows(tmp_path):
    """Each current row keeps its rotation when the depth axis rescales depths."""
    data = extract(tmp_path, {"RefCurrentSpeed": 2, "RefCurrentDirection": 0,
                              PROFILE: [[0, 1, 0], [50, 0.8, 0], [100, 0.5, 180]]})
    run, env = campaign_env(data, water_depths=[200])
    # Scale 200 / 100 = 2: depths 0, 50, 100 m become 0, 100, 200 m.
    assert env[PROFILE] == [[0, 1, 0], [100, 0.8, 0], [200, 0.5, 180]]
    assert env["WaterDepth"] == 200
    # The middle row carries 2 x 0.8 = 1.6 m/s at 0 degrees.
    assert env["RefCurrentSpeed"] * env[PROFILE][1][1] == pytest.approx(1.6)


@pytest.mark.parametrize("depth", [float("nan"), True, np.bool_(True), None, "200", 200j,
                                   np.timedelta64(200, "s"), 0, -50])
def test_water_depth_axis_refuses_invalid_depth(tmp_path, depth):
    from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import (
        CampaignMatrix, _apply_overrides)

    spec = ProjectInputSpec(**extract(tmp_path, {"RefCurrentSpeed": 2}))
    with pytest.raises((TypeError, ValueError), match="water_depth"):
        _apply_overrides(spec, {"water_depth": depth}, CampaignMatrix(water_depths=[200]))


@pytest.mark.parametrize("cell", [float("nan"), True, None, "fifty", np.timedelta64(50, "s")])
def test_water_depth_axis_refuses_malformed_raw_depth(tmp_path, cell):
    from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import (
        CampaignMatrix, _apply_overrides)

    spec = ProjectInputSpec(**extract(tmp_path, {"RefCurrentSpeed": 2,
                                                 PROFILE: [[0, 1, 0], [100, 0.5, 180]]}))
    spec.environment.raw_properties[PROFILE][1][0] = cell
    with pytest.raises((TypeError, ValueError), match="row 1 depth"):
        _apply_overrides(spec, {"water_depth": 200}, CampaignMatrix(water_depths=[200]))


def test_water_depth_axis_takes_numpy_integer(tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import (
        CampaignMatrix, _apply_overrides)

    spec = ProjectInputSpec(**extract(tmp_path, {"RefCurrentSpeed": 2,
                                                 PROFILE: [[0, 1, 0], [100, 0.5, 180]]}))
    spec.environment.raw_properties[PROFILE][1][0] = np.int32(100)
    run = _apply_overrides(spec, {"water_depth": np.int32(300)}, CampaignMatrix(water_depths=[200]))
    assert run.environment.water.depth == 300
    assert run.environment.raw_properties[PROFILE] == [[0, 1, 0], [300, 0.5, 180]]


@pytest.mark.parametrize("field", ["waves", "current", "wind"])
@pytest.mark.parametrize("value", [np.bool_(True), np.timedelta64(90, "s"), "east", 90j, float("nan")])
def test_direction_refuses_non_measurement(tmp_path, field, value):
    data = extract(tmp_path, {"RefCurrentSpeed": 2})
    target = {"trains": [{"direction": value}]} if field == "waves" else {"direction": value}
    data["environment"][field] = target
    with pytest.raises(ValueError, match="direction"):
        ProjectInputSpec(**data)


def test_direction_takes_numpy_integer(tmp_path):
    data = extract(tmp_path, {"RefCurrentSpeed": 2})
    data["environment"]["current"] = {"direction": np.int32(450)}
    assert ProjectInputSpec(**data).environment.current.direction == 90
