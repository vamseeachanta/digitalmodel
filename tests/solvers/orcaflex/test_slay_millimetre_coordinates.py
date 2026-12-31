"""Emitted S-lay endpoint and tensioner coordinates are whole millimetres (#2625).

Expected values come from the committed case table, worked by hand:
End A x = vessel x 0 + stinger origin x -91.1 + firing line 60.0 = -31.1 m;
the default tensioner lead is 10 m forward of it, -21.1 m; End B x is the
declared -2024.8 m; End B z is the coated radius 0.762 / 2 + 0.004 + 0.1
= 0.485 m. A radius between millimetres is raised to the next one, so the
anchor does not start below the seabed: 0.7622 / 2 + 0.104 = 0.4851 m
emits 0.486 m, where nearest rounding would give 0.485 m.
"""

import importlib.util
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.lines_builder import LinesBuilder
from digitalmodel.solvers.orcaflex.modular_generator.builders.winch_builder import WinchBuilder

ROOT = Path(__file__).resolve().parents[3]
CAMPAIGN = ROOT / "docs/domains/pipeline-installation/slay-campaign"
WINCH_KEY = "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"


def scenario(index=0):
    module_spec = importlib.util.spec_from_file_location(
        "preparation", ROOT / "scripts/orcaflex/prepare_slay_campaign.py")
    driver = importlib.util.module_from_spec(module_spec)
    module_spec.loader.exec_module(driver)
    table = yaml.safe_load((CAMPAIGN / "case-table.yml").read_text(encoding="utf-8"))
    return driver.case_spec(table["basis"], table["cases"][index])


def endpoints(spec):
    line = LinesBuilder(spec, BuilderContext()).build()["Lines"][0]
    return next(value for key, value in line.items() if key.startswith("Connection, "))


def tensioner_lead(spec):
    return WinchBuilder(spec, BuilderContext()).build()["Winches"][0][WINCH_KEY][0][1:4]


def test_campaign_endpoints_and_tensioner_lead_are_emitted_in_millimetres():
    spec = scenario()
    top, bottom = endpoints(spec)
    assert top[1:4] == [-31.1, 0.0, 0.0]
    assert bottom[1:4] == [-2024.8, 0.0, 0.485]
    assert tensioner_lead(spec) == [-21.1, 0.0, 0.0]


@pytest.mark.parametrize("declared", [True, False])
@pytest.mark.parametrize("heading", [0, 30, 180, 247.5])
def test_rounded_end_b_never_lengthens_the_span(declared, heading):
    spec = scenario(3)
    spec.equipment.vessel.orientation = [0, 0, heading]
    spec.equipment.vessel.position = [12.3456, -7.8912, 0.0004]
    if not declared:
        spec.equipment.slay_end_b_x = None
    origin = spec.equipment.stinger.origin_position[0] + spec.equipment.stinger.firing_line_length
    top, bottom = endpoints(spec)
    for value in (*top[1:4], *bottom[1:4]):
        assert value == round(value, 3)
        assert not (value == 0 and math.copysign(1.0, value) < 0)
    if declared:
        span = origin - spec.equipment.slay_end_b_x
        assert math.hypot(top[1] - bottom[1], top[2] - bottom[2]) <= span
        assert math.hypot(top[1] - bottom[1], top[2] - bottom[2]) > span - 0.002


def test_end_b_height_rounds_up_so_the_anchor_starts_on_the_seabed():
    spec = scenario()
    spec.pipeline.dimensions.outer_diameter = 0.7622  # coated radius 0.4851 m
    assert endpoints(spec)[1][3] == 0.486


def test_numpy_and_integer_coordinates_are_emitted_as_plain_floats():
    spec = scenario()
    spec.equipment.vessel.position = [np.int32(5), np.float32(0.25), np.int64(0)]
    spec.equipment.tensioner.position_on_vessel = [np.int32(-20), np.float64(1.23456), 0]
    top, _ = endpoints(spec)
    assert top[1:4] == [-26.1, 0.25, 0.0]
    lead = tensioner_lead(spec)
    assert lead == [-20.0, 1.235, 0.0]
    assert all(type(value) is float for value in (*top[1:4], *lead))


@pytest.mark.parametrize("bad", [math.nan, math.inf, None, True, np.bool_(False), 1 + 2j, "1.0"])
def test_tensioner_lead_refuses_non_finite_or_non_real_values(bad):
    spec = scenario()
    spec.equipment.tensioner.position_on_vessel = [-20.0, bad, 0.0]
    with pytest.raises((TypeError, ValueError), match="Tensioner lead y"):
        tensioner_lead(spec)


@pytest.mark.parametrize("bad", [math.nan, -math.inf, None, True, 1 + 2j, "0"])
def test_end_a_refuses_non_finite_or_non_real_vessel_position(bad):
    spec = scenario()
    spec.equipment.vessel.position = [0.0, bad, 0.0]
    with pytest.raises((TypeError, ValueError), match="S-lay End A y"):
        endpoints(spec)
