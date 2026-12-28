"""Synthetic environment and campaign regressions for the OrcaFlex generator."""

import math

import pytest

from digitalmodel.solvers.orcaflex.modular_generator.schema.beam_blade import ReferenceAxis
from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import CampaignMatrix, CampaignSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.environment import (
    Current, Waves, WaveTrain, Wind,
)

from .builders.test_environment_builder import _build, _make_env_spec
from .schema.test_campaign import _make_base_spec


@pytest.mark.parametrize("bad", [math.nan, -10, 0, True])
def test_campaign_tension(bad):
    with pytest.raises(ValueError, match="tensions"):
        CampaignMatrix(tensions=[500, bad])


def test_iterator_checks_edited_tension():
    campaign = CampaignSpec(base=_make_base_spec(s_lay=True), campaign={"tensions": [400]},
                            output_naming="{base_name}_{tension}")
    campaign.campaign.tensions[0] = math.nan
    with pytest.raises(ValueError, match="tension_value"):
        list(campaign.generate_run_specs())


def test_rotation_at_scaled_depth():
    key = "CurrentDepth, CurrentFactor, CurrentRotation"
    spec = _make_env_spec(current=dict(speed=2, profile=[[0, 1], [100, 0.5]]),
                          raw_properties={key: [[0, 1, 0], [100, 0.5, 90]]})
    campaign = CampaignSpec(base=spec, campaign={"water_depths": [200]},
                            output_naming="{base_name}_{water_depth}")
    _, run = next(campaign.generate_run_specs())
    assert _build(run)[key][-1] == [200, 0.5, 90]
    assert spec.environment.raw_properties[key][-1] == [100, 0.5, 90]


def test_replaced_current_drops_base_rotation():
    # Orcina current variation data. After the 200 m sweep the base row
    # [100, 0.5, 90] matches the replacement profile's [100, 0.5]; its
    # rotation would turn the 30° current to 120° at 100 m.
    key = "CurrentDepth, CurrentFactor, CurrentRotation"
    spec = _make_env_spec(current=dict(speed=2, profile=[[0, 1], [50, 0.5], [100, 0.2]]),
                          raw_properties={key: [[0, 1, 0], [50, 0.5, 90], [100, 0.2, 60]]})
    base = spec.environment
    replacement = dict(name="storm", waves=base.waves.model_dump(), wind=base.wind.model_dump(),
                       current=dict(speed=1, direction=30,
                                    profile=[[0, 1], [100, 0.5], [200, 0.1]]))
    campaign = CampaignSpec(base=spec, campaign={"water_depths": [200],
                                                 "environments": [replacement]},
                            output_naming="{base_name}_{water_depth}_{environment}")
    _, run = next(campaign.generate_run_specs())
    env = _build(run)
    assert env[key] == [[0, 1, 0], [100, 0.5, 0], [200, 0.1, 0]]
    assert env["RefCurrentDirection"] == 30
    assert spec.environment.raw_properties[key][1] == [50, 0.5, 90]


@pytest.mark.parametrize("parameter", ["environment.current", "environment.current.profile"])
def test_dotted_current_sweep_drops_base_rotation(parameter):
    # Orcina current variation data. A dotted sweep that replaces the current
    # or its whole profile must not keep the base row [100, 0.5, 90], which
    # matches the new [100, 0.5] after the 200 m depth sweep (30° to 120°).
    key = "CurrentDepth, CurrentFactor, CurrentRotation"
    spec = _make_env_spec(current=dict(speed=2, profile=[[0, 1], [50, 0.5], [100, 0.2]]),
                          raw_properties={key: [[0, 1, 0], [50, 0.5, 90], [100, 0.2, 60]]})
    profile = [[0, 1], [100, 0.5], [200, 0.1]]
    value = (dict(speed=1, direction=30, profile=profile)
             if parameter == "environment.current" else profile)
    campaign = CampaignSpec(base=spec, campaign={
        "water_depths": [200], "sweeps": [dict(parameter=parameter, values=[value], alias="c")]},
        output_naming="{base_name}_{water_depth}_{c}")
    _, run = next(campaign.generate_run_specs())
    env = _build(run)
    assert env[key] == [[0, 1, 0], [100, 0.5, 0], [200, 0.1, 0]]
    assert spec.environment.raw_properties[key][1] == [50, 0.5, 90]


def test_dotted_single_row_sweep_keeps_other_rotations():
    # Editing one row is not a replacement; untouched rows keep their rotation.
    key = "CurrentDepth, CurrentFactor, CurrentRotation"
    spec = _make_env_spec(current=dict(speed=2, profile=[[0, 1], [100, 0.5]]),
                          raw_properties={key: [[0, 1, 0], [100, 0.5, 90]]})
    campaign = CampaignSpec(base=spec, campaign={"sweeps": [dict(
        parameter="environment.current.speed", values=[1.5], alias="v")]},
        output_naming="{base_name}_{v}")
    _, run = next(campaign.generate_run_specs())
    assert _build(run)[key][-1] == [100, 0.5, 90]


def test_global_azimuth_contract():
    # Orcina direction conventions. North at global 90°, bearing 30° goes to 60°.
    for model in (WaveTrain, Current, Wind):
        assert "global" in model.model_fields["direction"].description
    spec = _make_env_spec(waves=dict(direction=60), current=dict(direction=60),
                          wind=dict(direction=60))
    spec.simulation.north_direction = 90
    env = _build(spec)
    assert env["WaveTrains"][0]["WaveDirection"] == 60
    assert env["RefCurrentDirection"] == env["WindDirection"] == 60


def test_wind_reference():
    with pytest.raises(ValueError, match="reference_height"):
        _build(_make_env_spec(wind=dict(speed=20, reference_height=5),
                              raw_properties={"WindType": "NPD spectrum", "WindSpectrumElevation": 5}))


def test_mixed_wave_fields():
    with pytest.raises(ValueError, match="trains"):
        Waves(trains=[{"period": 9}], height=5, phase=90)


@pytest.mark.parametrize("field,bad", [("height", False), ("direction", math.nan)])
def test_wave_sweep(field, bad):
    base = _make_env_spec(waves=dict(type="jonswap", height=4, tp=10))
    sweep = dict(parameter=f"environment.waves.trains.0.{field}", values=[bad], alias="axis")
    campaign = CampaignSpec(base=base, campaign={"sweeps": [sweep]},
                            output_naming="{base_name}_{axis}")
    with pytest.raises(ValueError, match=field):
        list(campaign.generate_run_specs())


@pytest.mark.parametrize("profile", [[[0, math.nan]], [[math.nan, 0.5], [110, 0]], [[0, True]]])
def test_finite_profile(profile):
    with pytest.raises(ValueError, match="profile"):
        _make_env_spec(current={"profile": profile})


@pytest.mark.parametrize("kind", ["Ochi-Hubble", "Torsethaugen"])
def test_spectrum_period(kind):
    with pytest.raises(ValueError, match=kind):
        _make_env_spec(waves=dict(type=kind, height=4, tz=8))
    args = {"tp": 10} if kind == "Torsethaugen" else {}
    wave = _build(_make_env_spec(waves=dict(type=kind, height=4, **args)))["WaveTrains"][0]
    assert wave["WaveHs"] == 4 and "WaveTz" not in wave
    assert wave.get("WaveTp") == args.get("tp")


def test_reference_axis_spacing():
    with pytest.raises(ValueError, match="reference axis"):
        ReferenceAxis(x=[0]*4, y=[0]*4, z=[0, 25, 25, 50])
