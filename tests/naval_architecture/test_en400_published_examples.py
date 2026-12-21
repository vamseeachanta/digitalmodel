# ABOUTME: Reproduces EN400 Examples 3.2 and 7.1 from their published inputs (#1760).
# ABOUTME: Tolerances derive from printed precision; altered-input regressions stay separate.
"""Published-input reproductions of two EN400 worked examples.

``test_en400_worked_examples.py`` keeps regressions for Examples 3.2 and 7.1
whose inputs differ from the published examples. The records in
``en400_published_examples.yaml`` carry the published inputs and printed
answers; each tolerance is half a unit of the printed answer's last digit.
"""

from decimal import Decimal
from pathlib import Path

import pytest
import yaml

RECORDS = yaml.safe_load(
    Path(__file__)
    .with_name("en400_published_examples.yaml")
    .read_text(encoding="utf-8")
)["examples"]
RECORD_IDS = [record["id"] for record in RECORDS]


def _record(example_id):
    return next(record for record in RECORDS if record["id"] == example_id)


def _printed_half_unit(record):
    """Half a unit of the last printed digit of the published answer."""
    printed = Decimal(record["published_answer"]["printed"])
    rounding = Decimal(str(record["published_answer"]["rounded_to"]))
    assert printed % rounding == 0, "printed answer must sit on its rounding step"
    return float(rounding) / 2.0


def _vertical_cg_after_loads(displacement_lt, initial_kg_ft, loads):
    from digitalmodel.naval_architecture.hydrostatics import (
        vertical_cg_after_weight_change,
    )

    kg_ft = initial_kg_ft
    for load in loads:
        kg_ft = vertical_cg_after_weight_change(
            displacement_lt=displacement_lt,
            initial_kg_ft=kg_ft,
            weight_lt=load["weight_lt"],
            weight_kg_ft=load["kg_ft"],
        )
        displacement_lt += load["weight_lt"]
    return kg_ft


def _compute(record, inputs):
    if record["id"] == "example_3_2":
        return _vertical_cg_after_loads(
            inputs["displacement_lt"], inputs["initial_kg_ft"], inputs["loads"]
        )
    if record["id"] == "example_7_1":
        from digitalmodel.naval_architecture.resistance import shaft_horsepower

        return shaft_horsepower(
            ehp=inputs["ehp_hp"],
            propulsive_coefficient=inputs["propulsive_coefficient"],
        )
    raise AssertionError(f"no calculation mapped for {record['id']}")


def test_records_cover_the_two_altered_examples():
    assert RECORD_IDS == ["example_3_2", "example_7_1"]
    for record in RECORDS:
        source = record["source"]
        assert source["document"] == "USNA EN400 Principles of Ship Performance"
        assert source["edition"] == "Summer 2020"
        assert isinstance(source["pdf_page"], int)
        assert source["printed_page"]
        assert record["published_answer"]["unit"]


@pytest.mark.parametrize("example_id", RECORD_IDS)
def test_published_inputs_reproduce_printed_answer(example_id):
    record = _record(example_id)
    computed = _compute(record, record["published_inputs"])
    printed = float(record["published_answer"]["printed"])
    assert abs(computed - printed) <= _printed_half_unit(record)


@pytest.mark.parametrize("example_id", RECORD_IDS)
def test_altered_regression_inputs_do_not_reproduce_printed_answer(example_id):
    record = _record(example_id)
    computed = _compute(record, record["altered_regression"]["inputs"])
    printed = float(record["published_answer"]["printed"])
    assert abs(computed - printed) > _printed_half_unit(record)


def test_example_3_2_net_load_matches_single_combined_moment():
    """Sequential API calls equal the one-step moment sum used in the text."""
    inputs = _record("example_3_2")["published_inputs"]
    displacement_lt = inputs["displacement_lt"]
    moment = displacement_lt * inputs["initial_kg_ft"]
    for load in inputs["loads"]:
        displacement_lt += load["weight_lt"]
        moment += load["weight_lt"] * load["kg_ft"]
    sequential = _vertical_cg_after_loads(
        inputs["displacement_lt"], inputs["initial_kg_ft"], inputs["loads"]
    )
    assert displacement_lt == pytest.approx(4217.0)
    assert sequential == pytest.approx(moment / displacement_lt, rel=1e-12)
