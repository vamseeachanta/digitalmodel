# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Component accounting and the comparison record of the published example."""

from pathlib import Path

import pytest
import yaml

from digitalmodel.naval_architecture import holtrop_diagnostics as diagnostics

FIXTURE = (
    Path(__file__).resolve().parents[1]
    / "fixtures/test_vectors/naval_architecture/holtrop_mennen.yaml"
)


@pytest.fixture
def fixture():
    return yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))


def test_every_fixture_row_is_sourced_and_enabled(fixture):
    """Only the 1982 example remains; rows without a source are not kept."""
    assert [row["id"] for row in fixture["test_cases"]] == [
        "holtrop_mennen_1982_example"
    ]
    assert fixture["test_cases"][0]["use_as_test"] is True
    assert "pp. 166-170" in fixture["references"][0]


def test_comparison_reports_paper_code_and_difference(fixture):
    case = fixture["test_cases"][0]
    rows = {row["quantity"]: row for row in diagnostics.compare_published(case)}
    assert set(rows) == set(case["outputs"])
    total = rows["rtotal_kn"]
    assert total["paper"] == 1793.26
    assert total["difference_pct"] == pytest.approx(
        100 * (total["code"] - 1793.26) / 1793.26
    )
    assert rows["rtr_kn"]["difference_pct"] is None  # printed value is zero


@pytest.mark.parametrize("change", ["missing", "unknown"])
def test_incomplete_published_outputs_are_refused(fixture, change):
    case = fixture["test_cases"][0]
    if change == "missing":
        del case["outputs"]["rw_kn"]
    else:
        case["outputs"]["ct_approx"] = 0.00385
    with pytest.raises(ValueError, match="do not match"):
        diagnostics.compare_published(case)


def test_component_accounting_includes_every_optional_term(fixture, monkeypatch):
    """Independent arithmetic on synthetic component stubs (SI).

    S=2, rho=10, V=3 -> qS=90; RF=5, (1+k)=2, RW=7,
    RAPP=11, RB=13, RTR=17, CA=1/10 -> RA=9 and RT=67.
    Hence CT=67/90 and PE=67*3=201. These are test inputs,
    not empirical coefficients or published hull performance.
    """
    hm = diagnostics.hm
    monkeypatch.setattr(diagnostics.hc, "RHO_SW", 10)
    for name, value in {
        "wetted_surface_holtrop": 2,
        "form_factor_k1": 2,
        "frictional_resistance": 5,
        "wave_resistance": 7,
        "appendage_resistance": 11,
        "bulbous_bow_resistance": 13,
        "transom_resistance": 17,
        "correlation_allowance": 0.1,
        "total_resistance": 67,
    }.items():
        monkeypatch.setattr(hm, name, lambda *args, _value=value, **kwargs: _value)
    row = diagnostics.diagnose(fixture["test_cases"][0], speed=3)
    assert row["rapp_n"] == 11
    assert row["rb_n"] == 13
    assert row["rtr_n"] == 17
    assert row["ra_n"] == 9
    assert row["component_sum_n"] == 67
    assert row["rt_n"] == 67
    assert row["ct"] == pytest.approx(67 / 90)
    assert row["effective_power_w"] == 201


@pytest.mark.parametrize("speed", [None, 3.0, 10.0])
def test_real_component_sum(fixture, speed):
    """Accounting identity with bulb, transom and appendages present."""
    row = diagnostics.diagnose(fixture["test_cases"][0], speed=speed)
    assert row["rapp_n"] > 0 and row["rb_n"] > 0
    assert (row["rtr_n"] > 0) == (speed is not None)  # FnT = 5.433 at 25 knots
    assert row["rt_n"] == pytest.approx(row["component_sum_n"], rel=1e-12)
