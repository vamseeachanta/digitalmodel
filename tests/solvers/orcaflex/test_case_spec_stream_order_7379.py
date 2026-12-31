"""A neutral wave stream_order reaches the generated model or is refused (follow-up to #7379).

WaveTrain has no stream_order field, so the bridge once passed the key to a
field that pydantic dropped: every order gave the same model. The bridge now
writes it as raw_properties.WaveTrains[0].WaveStreamFunctionOrder, the layer
the environment builder reads (as riser_database/drilling_riser_bridge.py does).

Accepted domain: a finite whole number >= 1 on a Dean stream wave. Booleans,
NumPy booleans, masked entries, NaN, inf, None, timedelta, datetime, complex,
text and fractions are refused, as is an order on any other wave theory.
"""
import copy
import datetime

import numpy as np
import pytest
import yaml

from digitalmodel.parametrics.case_spec import CaseSpecError, full_factorial
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.environment_builder import (
    EnvironmentBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

from tests.solvers.orcaflex.test_case_spec_bridge_7287 import RISER, RISER_TEMPLATE


def _with_order(order):
    case = copy.deepcopy(RISER)
    case["environment"]["wave"]["stream_order"] = order
    return case


def _trains(spec):
    return EnvironmentBuilder(spec, BuilderContext()).build()["Environment"]["WaveTrains"]


def test_stream_order_changes_the_spec_and_the_built_model():
    s5, s12 = to_modular_spec(_with_order(5)), to_modular_spec(_with_order(12))
    assert s5.model_dump() != s12.model_dump()
    assert s12.environment.raw_properties["WaveTrains"][0]["WaveStreamFunctionOrder"] == 12
    assert _trains(s12)[0]["WaveStreamFunctionOrder"] == 12
    assert _trains(s5)[0]["WaveStreamFunctionOrder"] == 5


def test_template_order_builds_the_same_wave_train_as_the_template():
    # The template gives stream_order 5; the typed spec drops it and the builder
    # writes its Dean stream default, also 5. The bridged case writes 5 itself.
    template = yaml.safe_load(RISER_TEMPLATE.read_text(encoding="utf-8"))
    assert template["environment"]["waves"]["stream_order"] == 5
    reference = ProjectInputSpec(**template)
    assert _trains(to_modular_spec(RISER)) == _trains(reference)


def test_factorial_axis_on_stream_order_gives_distinct_models():
    cases = full_factorial(RISER, {"environment.wave.stream_order": [3, 5, 9]})
    orders = [_trains(to_modular_spec(c))[0]["WaveStreamFunctionOrder"] for c in cases]
    assert orders == [3, 5, 9]


@pytest.mark.parametrize("order", [np.int64(7), np.int32(7), 7.0, np.float64(7.0)])
def test_numpy_and_whole_float_orders_are_written_as_int(order):
    raw = to_modular_spec(_with_order(order)).environment.raw_properties
    written = raw["WaveTrains"][0]["WaveStreamFunctionOrder"]
    assert written == 7 and type(written) is int


@pytest.mark.parametrize("order", [
    True, np.bool_(True), np.ma.masked, float("nan"), float("inf"), None,
    np.timedelta64(5, "s"), datetime.timedelta(seconds=5), np.datetime64("2026-01-01"),
    datetime.datetime(2026, 1, 1), 5 + 0j, "5", "five", 5.5, 0, -3, np.int64(0), 10**400,
])
def test_outside_domain_order_is_refused(order):
    with pytest.raises(CaseSpecError, match="stream_order"):
        to_modular_spec(_with_order(order))


@pytest.mark.parametrize("theory", ["airy", "jonswap", None])
def test_order_on_a_non_dean_stream_wave_is_refused(theory):
    case = _with_order(5)
    wave = case["environment"]["wave"]
    if theory is None:
        del wave["theory"]
    else:
        wave["theory"] = theory
    if theory == "jonswap":
        wave["hs_m"] = wave.pop("height_m")
        wave["tp_s"] = wave.pop("period_s")
    with pytest.raises(CaseSpecError, match="stream_order"):
        to_modular_spec(case)


def test_order_with_dean_stream_spellings_and_kinematic_viscosity():
    case = _with_order(9)
    case["environment"]["wave"]["theory"] = "Dean stream"
    case["environment"]["kinematic_viscosity_m2_s"] = 1.35e-6
    raw = to_modular_spec(case).environment.raw_properties
    assert raw["KinematicViscosity"] == 1.35e-6
    assert raw["WaveTrains"][0]["WaveStreamFunctionOrder"] == 9


def test_no_stream_order_writes_no_raw_train():
    case = copy.deepcopy(RISER)
    del case["environment"]["wave"]["stream_order"]
    assert "WaveTrains" not in to_modular_spec(case).environment.raw_properties


def test_every_mapped_environment_key_lands_in_a_schema_field():
    # A mapped key with no pydantic field is dropped without a message (point 1).
    from digitalmodel.parametrics import case_spec_orcaflex as bridge
    from digitalmodel.solvers.orcaflex.modular_generator.schema import environment as schema

    tables = [({f for f, _ in bridge._WAVE.values()}, schema.WaveTrain),
              (set(bridge._CURRENT.values()), schema.Current),
              (set(bridge._WIND.values()), schema.Wind),
              (set(bridge._SEABED.values()) - {"normal", "shear"}, schema.Seabed),
              ({"normal", "shear"}, schema.SeabedStiffness)]
    for fields, model in tables:
        assert fields <= set(model.model_fields), (model.__name__, fields - set(model.model_fields))
