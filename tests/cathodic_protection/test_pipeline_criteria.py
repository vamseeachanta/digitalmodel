"""Illustrative inputs only. No standard values are asserted."""
import json
import math
from pathlib import Path

import pytest

from digitalmodel.cathodic_protection.pipeline_attenuation import line_parameters
from digitalmodel.cathodic_protection.pipeline_criteria import load_criteria


@pytest.fixture
def inputs():
    path = Path(__file__).with_name("synthetic_pipeline_criteria.json")
    return json.loads(path.read_text(encoding="utf-8"))


def read(tmp_path, data):
    path = tmp_path / "criteria.json"
    path.write_text(json.dumps(data), encoding="utf-8")
    return load_criteria(path)


def test_spacing_and_signed_potentials(tmp_path, inputs):
    criteria = read(tmp_path, inputs)
    assert criteria.model_dump() == inputs
    line = line_parameters(0.6, 0.01, 1.7e-7, 10000, "Synthetic coating", experimental=True)
    result = criteria.screen(line)
    # cosh(ln 2) = (2 + 1/2)/2 = 1.25 = 0.625/0.5.
    assert result.spacing.spacing_m * line.alpha_per_m == pytest.approx(2 * math.log(2))
    assert result.drain_potential_V == -1.125
    assert result.midpoint_potential_V == -1.0
    assert result.criteria == criteria
    assert result.spacing.interior_drain_current_A > 0


@pytest.mark.parametrize("bad", [0, -0.2, 0.7, True, "0.2", float("inf"), float("nan")])
def test_invalid_minimum(tmp_path, inputs, bad):
    inputs["minimum_protective_shift_V"]["value"] = bad
    with pytest.raises(ValueError):
        read(tmp_path, inputs)


@pytest.mark.parametrize("key", ["natural_potential_V", "drain_shift_limit_V",
                                 "minimum_protective_shift_V"])
def test_source_required(tmp_path, inputs, key):
    inputs[key]["source"] = " "
    with pytest.raises(ValueError):
        read(tmp_path, inputs)


def test_ambiguous_file(tmp_path, inputs):
    path = tmp_path / "criteria.json"
    path.write_text('{"reference_electrode":"other",' + json.dumps(inputs)[1:])
    with pytest.raises(ValueError, match="duplicate"):
        load_criteria(path)
