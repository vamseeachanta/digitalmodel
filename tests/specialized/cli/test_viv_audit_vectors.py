"""Audit 4274: keep VIV reference values and CLI test collection executable."""

from importlib import import_module
from pathlib import Path

import pytest
import yaml


def test_viv_reynolds_vector_matches_input_tuple():
    fixture = (
        Path(__file__).parents[2]
        / "fixtures/test_vectors/viv_pipeline_subsea/viv_strouhal_and_screening.yaml"
    )
    data = yaml.safe_load(fixture.read_text(encoding="utf-8"))
    inputs = {row["symbol"]: row["test_value"] for row in data["inputs"]}
    outputs = {row["symbol"]: row for row in data["outputs"]}

    # Re = V*D/nu, from the fixture equation, gives 370370.370370... .
    # The former 555555.556 used V=1.5 instead of the fixture's V=1.0 m/s.
    expected_reynolds = inputs["V"] * inputs["D"] / inputs["nu"]
    assert outputs["Re"]["test_expected"] == pytest.approx(
        expected_reynolds, rel=0, abs=outputs["Re"]["tolerance"]
    )
    assert outputs["f_s"]["test_expected"] == pytest.approx(
        inputs["St"] * inputs["V"] / inputs["D"],
        rel=0,
        abs=outputs["f_s"]["tolerance"],
    )


def test_viv_cli_tests_do_not_skip_collection():
    # A skip in this module previously hid all advertised CLI integration tests.
    # Import inside the test so that a module-level skip becomes a failure here.
    try:
        module = import_module("tests.specialized.cli.test_viv_analysis_cli")
    except pytest.skip.Exception as exc:
        pytest.fail(f"VIV CLI integration module skipped collection: {exc}")
    assert callable(module.TestNaturalFreqCommand.test_basic_natural_frequency)
