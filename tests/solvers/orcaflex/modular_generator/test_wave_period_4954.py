"""Spectral waves take an explicit Tp or Tz; regular waves keep period (#4954).

Before #4954 the schema documented ``waves.period`` as Tp and the environment
builder wrote it as ``WaveTz`` for spectral waves. For JONSWAP with gamma 3.3,
Tz = 0.778 Tp, so a 10 s "Tp" became a sea state with Tp = 12.86 s.

The tests use the typed schema and the builders only; no OrcaFlex licence.
"""

from __future__ import annotations

import math
import re
from pathlib import Path

import numpy as np
import pytest
import yaml
from pydantic import ValidationError

from digitalmodel._jonswap import zero_crossing_to_peak_period
from digitalmodel.common import fast_yaml
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.environment_builder import (
    EnvironmentBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.extractor import MonolithicExtractor
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema._overrides import (
    apply_dotted_override,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.environment import WaveTrain

ROOT = Path(__file__).resolve().parents[4]
SPECTRAL = ["jonswap", "JONSWAP", "pierson_moskowitz", "Torsethaugen"]


def _spec(waves, raw=None):
    environment = {
        "water": {"depth": 100},
        "seabed": {"stiffness": {"normal": 0, "shear": 0}},
        "waves": waves,
    }
    if raw is not None:
        environment["raw_properties"] = {"WaveTrains": raw}
    return ProjectInputSpec.model_validate({
        "metadata": {
            "name": "wave period", "description": "synthetic",
            "structure": "generic", "operation": "in-place",
        },
        "environment": environment,
        "generic": {},
    })


def _train(waves, raw=None):
    spec = _spec(waves, raw)
    return EnvironmentBuilder(spec, BuilderContext()).build()["Environment"]["WaveTrains"][0]


# ------------------------------------------------------------------ refusals
@pytest.mark.parametrize("wave_type", SPECTRAL)
def test_bare_period_for_a_spectral_wave_is_refused_naming_both_choices(wave_type):
    with pytest.raises(ValidationError) as error:
        WaveTrain(type=wave_type, height=3, period=10)
    message = str(error.value)
    assert "'tp'" in message and "'tz'" in message
    assert "WaveTp" in message and "WaveTz" in message


def test_tp_and_tz_together_are_refused():
    with pytest.raises(ValidationError, match="not both"):
        WaveTrain(type="jonswap", height=3, tp=10, tz=7.8)


@pytest.mark.parametrize("key", ["tp", "tz"])
@pytest.mark.parametrize("wave_type", ["airy", "dean_stream", "Stokes' 5th", "cnoidal"])
def test_regular_wave_refuses_tp_and_tz(wave_type, key):
    with pytest.raises(ValidationError, match="spectral waves only"):
        WaveTrain(type=wave_type, height=3, **{key: 10})


def test_spectral_wave_without_any_period_is_refused():
    with pytest.raises(ValueError, match="needs 'tp'"):
        _train({"type": "jonswap", "height": 3})


def test_period_assigned_without_validation_is_refused_by_the_builder():
    spec = _spec({"type": "jonswap", "height": 3, "tz": 8})
    spec.environment.waves.trains[0].period = 8
    with pytest.raises(ValueError, match="not a bare 'period'"):
        EnvironmentBuilder(spec, BuilderContext()).build()


def test_campaign_sweep_of_period_on_a_spectral_base_is_refused():
    spec = _spec({"type": "jonswap", "height": 3, "tz": 8})
    with pytest.raises(ValueError, match="trains.0.period") as error:
        apply_dotted_override(spec, "environment.waves.trains.0.period", 10)
    assert "'tp'" in str(error.value.__cause__)
    swept = apply_dotted_override(spec, "environment.waves.trains.0.tz", 10)
    assert swept.environment.waves.trains[0].tz == 10


# ------------------------------------------------------------- written field
@pytest.mark.parametrize("wave_type", SPECTRAL)
def test_tp_is_written_as_wave_tp_and_tz_as_wave_tz(wave_type):
    tp_train = _train({"type": wave_type, "height": 3, "tp": 10})
    assert tp_train["WaveTp"] == 10 and "WaveTz" not in tp_train
    tz_train = _train({"type": wave_type, "height": 3, "tz": 7.8})
    assert tz_train["WaveTz"] == 7.8 and "WaveTp" not in tz_train


def test_typed_key_replaces_the_opposite_key_of_the_raw_train():
    raw_tz = [{"Name": "W", "WaveType": "JONSWAP", "WaveHs": 3, "WaveTz": 8}]
    train = _train({"type": "jonswap", "height": 3, "tp": 10}, raw_tz)
    assert train["WaveTp"] == 10 and "WaveTz" not in train
    raw_tp = [{"Name": "W", "WaveType": "JONSWAP", "WaveHs": 3, "WaveTp": 10}]
    train = _train({"type": "jonswap", "height": 3, "tz": 8}, raw_tp)
    assert train["WaveTz"] == 8 and "WaveTp" not in train


def test_tp_over_an_automatic_jonswap_train_is_refused():
    raw = [{"Name": "W", "WaveType": "JONSWAP", "WaveJONSWAPParameters": "Automatic",
            "WaveHs": 3, "WaveTz": 8}]
    with pytest.raises(ValueError, match="Automatic"):
        _train({"type": "jonswap", "height": 3, "tp": 10}, raw)
    assert _train({"type": "jonswap", "height": 3, "tz": 8}, raw)["WaveTz"] == 8


@pytest.mark.parametrize("field", ["period", "tp", "tz"])
def test_ochi_hubble_refuses_prescribed_period(field):
    with pytest.raises(ValidationError, match="Ochi-Hubble"):
        WaveTrain(type="Ochi-Hubble", height=3, **{field: 9})


def test_raw_period_is_kept_when_the_typed_train_gives_none():
    raw = [{"Name": "W", "WaveType": "JONSWAP", "WaveHs": 3, "WaveTz": 9}]
    assert _train({"type": "JONSWAP", "height": 3}, raw)["WaveTz"] == 9


def test_ochi_hubble_omits_derived_period():
    raw = [{"Name": "W", "WaveType": "Ochi-Hubble", "WaveHs": 3, "WaveTz": 9}]
    assert "WaveTz" not in _train({"type": "Ochi-Hubble", "height": 3}, raw)


@pytest.mark.parametrize("waves, expected", [
    ({"type": "airy", "height": 2, "period": 6}, 6),
    ({"type": "dean_stream", "height": 2}, 8),
])
def test_regular_wave_keeps_period(waves, expected):
    train = _train(waves)
    assert train["WavePeriod"] == expected
    assert not {"WaveTp", "WaveTz"} & train.keys()


def test_flat_spec_fields_wrap_tp_and_tz():
    spec = _spec({"type": "jonswap", "height": 3, "tp": 11})
    assert spec.environment.waves.tp == 11
    assert spec.environment.waves.tz is None
    assert spec.environment.waves.period is None


# ---------------------------------------------------------------- extraction
@pytest.mark.parametrize("raw, expected", [
    ({"WaveType": "JONSWAP", "WaveHs": 3.5, "WaveTz": 8.0}, {"tz": 8.0}),
    ({"WaveType": "JONSWAP", "WaveHs": 3.5, "WaveTp": 10.0}, {"tp": 10.0}),
    ({"WaveType": "JONSWAP", "WaveHs": 3.5, "WaveTz": 8.0, "WaveTp": 10.3}, {"tz": 8.0}),
    ({"WaveType": "Airy", "WaveHeight": 2.0, "WavePeriod": 6.0}, {"period": 6.0}),
])
def test_extractor_keeps_the_meaning_of_the_period(tmp_path, raw, expected):
    lines = ["Environment:", "  WaterDepth: 100", "  WaveTrains:"]
    lines += [f"    {'-' if i == 0 else ' '} {key}: {value}" for i, (key, value) in enumerate(raw.items())]
    path = tmp_path / "model.yml"
    path.write_text("\n".join(lines) + "\n", encoding="utf-8")
    train = MonolithicExtractor(path)._extract_environment()["waves"]["trains"][0]
    assert {key: train[key] for key in ("period", "tp", "tz") if key in train} == expected


# ------------------------------------------------------------ parameters.yml
@pytest.mark.parametrize("waves, key, value", [
    ({"type": "jonswap", "height": 3, "tp": 10}, "tp", 10),
    ({"type": "jonswap", "height": 3, "tz": 7.8}, "tz", 7.8),
    ({"type": "airy", "height": 2, "period": 6}, "period", 6),
])
def test_parameters_file_labels_the_period_by_its_meaning(tmp_path, waves, key, value):
    ModularModelGenerator.from_spec(_spec(waves)).generate(tmp_path)
    params = yaml.safe_load((tmp_path / "inputs/parameters.yml").read_text(encoding="utf-8"))
    present = {name: params[name] for name in ("period", "tp", "tz") if name in params}
    assert present == {key: value}


# ---------------------------------------------- Tz/Tp relation in the message
def _tz_over_tp_by_trapezoid(gamma: float) -> float:
    """Tz/Tp of S(w) = w**-5 exp(-1.25 (wp/w)**4) gamma**a, wp = 1 rad/s.

    Independent of digitalmodel._jonswap: dimensional spectrum, log-spaced
    grid on [0.2, 400] rad/s, trapezoid rule, sigma 0.07 below and 0.09
    above the peak. Tz = 2 pi sqrt(m0/m2) with angular moments; Tp = 2 pi.
    The m2 tail above 400 rad/s is 1/(2*400**2), below 1e-5 of m2.
    """
    w = np.geomspace(0.2, 400.0, 400_001)
    sigma = np.where(w <= 1.0, 0.07, 0.09)
    s = w**-5 * np.exp(-1.25 / w**4) * gamma ** np.exp(-((w - 1.0) ** 2) / (2 * sigma**2))
    m0 = np.sum((s[1:] + s[:-1]) / 2 * np.diff(w))
    m2 = np.sum(((w**2 * s)[1:] + (w**2 * s)[:-1]) / 2 * np.diff(w))
    return math.sqrt(m0 / m2)


@pytest.mark.parametrize("gamma", [1.0, 2.0, 3.3, 5.0, 7.0])
def test_tz_over_tp_against_a_numerical_integration_of_jonswap(gamma):
    """The derived relation agrees with an independent integration to 0.05 %.

    The DNV-RP-C205 (2010) polynomial Tz/Tp = 0.6673 + 0.05037 g - 0.006230 g**2
    + 0.0003341 g**3 is a fit to the same quantity; it agrees to 0.3 %.
    """
    integrated = _tz_over_tp_by_trapezoid(gamma)
    assert zero_crossing_to_peak_period(gamma) == pytest.approx(integrated, rel=5e-4)
    fit = 0.6673 + 0.05037 * gamma - 0.006230 * gamma**2 + 0.0003341 * gamma**3
    assert fit == pytest.approx(integrated, rel=3e-3)


def test_factor_quoted_in_the_refusal_matches_gamma_3_3():
    """Hand value: 0.6673 + 0.16622 - 0.06784 + 0.01201 = 0.7777 at gamma 3.3."""
    with pytest.raises(ValidationError) as error:
        WaveTrain(type="jonswap", height=3, period=10)
    quoted = float(re.search(r"Tz = ([0-9.]+) Tp", str(error.value)).group(1))
    assert quoted == pytest.approx(_tz_over_tp_by_trapezoid(3.3), abs=0.005)
    # Effect of the old behaviour on the shallow-tanker example: a 10 s period
    # documented as Tp was written as Tz 10 s, a peak period of 12.86 s.
    assert 10 / _tz_over_tp_by_trapezoid(3.3) == pytest.approx(12.86, abs=0.01)


# ------------------------------------------------------------ committed specs
def _committed_spectral_specs():
    for path in sorted((ROOT / "docs").rglob("spec.yml")):
        text = path.read_text(encoding="utf-8")
        if re.search(r"^\s+t[pz]:", text, re.M):
            yield path


@pytest.mark.parametrize(
    "path", list(_committed_spectral_specs()), ids=lambda p: p.parent.name,
)
def test_committed_spec_period_key_matches_its_raw_export(path):
    """Where a raw wave train is stored, the typed key is the raw key (model unchanged)."""
    data = fast_yaml.safe_load(path.read_text(encoding="utf-8"))
    environment = data["environment"]
    waves = environment["waves"]
    trains = waves.get("trains") or [waves]
    raw_trains = environment.get("raw_properties", {}).get("WaveTrains") or []
    for train, raw in zip(trains, raw_trains):
        native = {"tp": "WaveTp", "tz": "WaveTz"}
        for key, native_key in native.items():
            if key in train and native_key in raw:
                assert raw[native_key] == train[key]
        if "tp" in train:
            assert "WaveTz" not in raw
        if "tz" in train:
            assert "WaveTz" in raw or "WaveTp" not in raw
