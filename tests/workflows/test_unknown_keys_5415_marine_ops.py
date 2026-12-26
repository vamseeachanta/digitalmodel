"""weather-window, lifting-lug-design and passing-ship refuse a key they do not read (#5415).

Each accepted a misspelled key in its block (rows ``open`` in
docs/audits/unused-inputs-2026-12-20.csv). In the weather-window ``operation``
and ``metocean`` blocks a misspelled optional input (``time_step_hours``,
``required_workability_pct``) fell back to its default silently.
"""

from __future__ import annotations

import copy
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.engine import engine

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "examples/workflows"

# (example folder, block, nested path of the misspelled key or ())
CASES = [
    ("weather-window", "weather_window", ()),
    ("weather-window", "weather_window", ("operation",)),
    ("weather-window", "weather_window", ("metocean",)),
    ("weather-window", "weather_window", ("outputs",)),
    ("lifting-lug-design", "lifting_lug", ()),
    ("lifting-lug-design", "lifting_lug", ("design",)),
    ("lifting-lug-design", "lifting_lug", ("outputs",)),
    ("passing-ship", "passing_ship", ()),
]


def _example(name: str) -> dict:
    return yaml.safe_load((EXAMPLES / name / "input.yml").read_text(encoding="utf-8"))


def _run(cfg: dict, tmp_path: Path) -> dict:
    cfg = copy.deepcopy(cfg)
    if "passing_ship" in cfg:
        cfg["passing_ship"]["output_dir"] = str(tmp_path)
    return engine(cfg=cfg, embed=True, root_folder=str(tmp_path), log_to_file=False)


@pytest.mark.parametrize("name, block, nested", CASES,
                         ids=[f"{c[0]}:{'.'.join((c[1],) + c[2])}" for c in CASES])
def test_misspelled_key_is_refused_with_its_name(name, block, nested, tmp_path):
    cfg = _example(name)
    target = cfg[block]
    for key in nested:
        target = target[key]
    target["zz_misspelled_key"] = 1.0
    where = ".".join((block,) + nested)
    with pytest.raises(ValueError, match=rf"{where}: unknown key\(s\) \['zz_misspelled_key'\]"):
        _run(cfg, tmp_path)


@pytest.mark.parametrize("name, block", sorted({(c[0], c[1]) for c in CASES}))
def test_example_still_runs(name, block, tmp_path):
    assert block in _run(_example(name), tmp_path)


def test_misspelled_time_step_no_longer_falls_back_to_three_hours(tmp_path):
    # ``time_step_hours`` misspelled as ``time_step_hrs`` used to run with 3 h.
    cfg = _example("weather-window")
    metocean = cfg["weather_window"]["metocean"]
    metocean["time_step_hrs"] = metocean.pop("time_step_hours")
    with pytest.raises(ValueError, match=r"weather_window.metocean: unknown key\(s\) \['time_step_hrs'\]"):
        _run(cfg, tmp_path)


def test_misspelled_workability_target_is_not_dropped(tmp_path):
    # Without the check the target was dropped and only window fit was judged.
    cfg = _example("weather-window")
    operation = cfg["weather_window"]["operation"]
    operation["required_workability"] = operation.pop("required_workability_pct")
    with pytest.raises(ValueError, match=r"weather_window.operation: unknown key\(s\) \['required_workability'\]"):
        _run(cfg, tmp_path)


@pytest.mark.parametrize("key", [1, True, None])
def test_non_text_key_is_refused(key, tmp_path):
    cfg = _example("weather-window")
    cfg["weather_window"]["operation"][key] = 1.0
    with pytest.raises(ValueError, match=r"weather_window.operation: unknown key"):
        _run(cfg, tmp_path)


@pytest.mark.parametrize("name, block", [("weather-window", "weather_window"),
                                         ("lifting-lug-design", "lifting_lug")])
def test_case_block_stays_free_text(name, block, tmp_path):
    # Names and notes are harmless: ``case`` may hold any field.
    cfg = _example(name)
    cfg[block]["case"]["analyst_note"] = "screen only"
    assert _run(cfg, tmp_path)[block]["screening_status"]


# The passing-ship config classes are Pydantic models without ``extra="forbid"``,
# so they drop a key they do not know: the nested keys are declared here.
PASSING_SHIP_NESTED = ["moored_vessel", "passing_vessel", "environment", "calculation"]


@pytest.mark.parametrize("nested", PASSING_SHIP_NESTED)
def test_passing_ship_nested_misspelled_key_is_refused(nested, tmp_path):
    cfg = _example("passing-ship")
    cfg["passing_ship"][nested]["zz_misspelled_key"] = 1.0
    with pytest.raises(ValueError,
                       match=rf"passing_ship.{nested}: unknown key\(s\) \['zz_misspelled_key'\]"):
        _run(cfg, tmp_path)


def test_misspelled_water_depth_no_longer_falls_back_to_infinite_depth(tmp_path):
    # ``water_dept: 20`` used to run with water_depth None (infinite depth);
    # ``water_depth: 20`` is refused as an unqualified finite depth (PS-04).
    cfg = _example("passing-ship")
    environment = cfg["passing_ship"]["environment"]
    environment.pop("water_depth")
    environment["water_dept"] = 20.0
    with pytest.raises(ValueError,
                       match=r"passing_ship.environment: unknown key\(s\) \['water_dept'\]"):
        _run(cfg, tmp_path)


def test_passing_ship_declared_keys_match_the_config_models():
    # The declared keys must follow the models, or a real field is refused.
    from digitalmodel.common.block_keys import BLOCK_KEYS
    from digitalmodel.hydrodynamics.passing_ship.configuration import (
        CalculationConfig, EnvironmentalConfig, VesselConfig)

    spec = BLOCK_KEYS["passing_ship"]
    models = {"moored_vessel": VesselConfig, "passing_vessel": VesselConfig,
              "environment": EnvironmentalConfig, "calculation": CalculationConfig}
    for block, model in models.items():
        assert set(spec[block]) == set(model.model_fields), block


@pytest.mark.parametrize("key", [float("nan"), None, True, 1, np.int64(1), ""],
                         ids=["nan", "none", "bool", "int", "np_int64", "empty"])
def test_passing_ship_environment_odd_key_is_refused(key, tmp_path):
    cfg = _example("passing-ship")
    cfg["passing_ship"]["environment"][key] = 20.0
    with pytest.raises(ValueError, match=r"passing_ship.environment: unknown key"):
        _run(cfg, tmp_path)
