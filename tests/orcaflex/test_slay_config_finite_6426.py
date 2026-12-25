"""SLayConfig refuses infinite inputs and unknown keywords (#6426)."""

import math

import numpy as np
import pytest
from pydantic import ValidationError

from digitalmodel.orcaflex.pipelay_analysis import PipelayPipeProperties, SLayConfig

FIELDS = [
    "water_depth",
    "stinger_radius",
    "stinger_length",
    "lay_tension",
    "strain_limit_overbend",
    "strain_limit_sagbend",
]


def _pipe():
    return PipelayPipeProperties(
        outer_diameter=0.3239, wall_thickness=0.016195, coating_thickness=0.0
    )


@pytest.mark.parametrize("field", FIELDS)
@pytest.mark.parametrize("value", [math.inf, -math.inf, math.nan, np.float64("inf")])
def test_non_finite_refused(field, value):
    with pytest.raises(ValidationError):
        SLayConfig(pipe=_pipe(), **{field: value})


@pytest.mark.parametrize("value", [math.inf, -math.inf, math.nan])
def test_non_finite_departure_angle_refused(value):
    with pytest.raises(ValidationError):
        SLayConfig(departure_angle=value)


def test_unknown_keyword_refused():
    with pytest.raises(ValidationError):
        SLayConfig(stinger_raduis=120.0)


def test_finite_and_numpy_inputs_still_accepted():
    cfg = SLayConfig(
        pipe=_pipe(), stinger_radius=np.float64(120.0), lay_tension=np.int32(500)
    )
    # D / (2 R) = 0.3239 / 240 = 0.00134958333...
    assert cfg.calculate_overbend_stress()["overbend_bending_strain"] == pytest.approx(
        0.3239 / 240.0, rel=1e-12
    )
    assert cfg.lay_tension == 500.0


def test_np_float32_infinity_refused():
    with pytest.raises(ValidationError):
        SLayConfig(stinger_length=np.float32("inf"))


def test_all_inputs_missing_uses_finite_defaults():
    # No keyword given: defaults apply. Default pipe D = 0.3238 m, R = 120 m,
    # so the overbend strain is 0.3238 / 240 = 0.00134916666... and the
    # utilisation against the 0.002 limit is 0.674583333...
    out = SLayConfig().calculate_overbend_stress()
    assert out["overbend_bending_strain"] == pytest.approx(0.3238 / 240.0, rel=1e-12)
    assert out["overbend_strain_utilisation"] == pytest.approx(0.3238 / 240.0 / 0.002, rel=1e-12)
