"""Allowable fatigue damage eta (Table 2-2) and natural-frequency factor gamma_f
(Table 2-3), DNV-RP-F105 (2006) (#7298)."""
import json
from pathlib import Path

import pytest

from digitalmodel.data_systems import engineering_databases as catalogues
from digitalmodel.subsea.pipeline.free_span.span_cases import (
    evaluate_case,
    expand_cases,
    factors_from_catalogue,
    gamma_f_from_catalogue,
)

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/free_span"


@pytest.mark.parametrize(("safety_class", "eta"), [("low", 1.0), ("normal", 0.5), ("high", 0.25)])
def test_eta_matches_f105_2006_table_2_2(safety_class, eta):
    """DNV-RP-F105 (February 2006) Table 2-2, p. 18: eta = 1.0 (low), 0.5 (normal),
    0.25 (high)."""
    factors = factors_from_catalogue(safety_class, DIRECTORY, include_eta=True)
    assert factors["eta"]["value"] == eta
    assert factors["eta"]["source"] == (
        f"DNV-RP-F105 (2006) Table 2-2, safety class {safety_class}")


def test_eta_falls_as_safety_class_rises():
    values = [factors_from_catalogue(c, DIRECTORY, include_eta=True)["eta"]["value"]
              for c in ("low", "normal", "high")]
    assert values == [1.0, 0.5, 0.25]


def _copy_catalogue(tmp_path, edit):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((DIRECTORY / name).read_text(encoding="utf-8"),
                                     encoding="utf-8")
    data = json.loads((DIRECTORY / "data.json").read_text(encoding="utf-8"))
    edit(data["records"])
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")


@pytest.mark.parametrize("value", [0.0, -0.5, 1.2])
def test_catalogue_refuses_eta_outside_zero_to_one(tmp_path, value):
    def edit(records):
        next(r for r in records if r["factor"] == "eta")["value"] = value
    _copy_catalogue(tmp_path, edit)
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_free_span(tmp_path)


def test_catalogue_still_refuses_a_safety_factor_below_one(tmp_path):
    def edit(records):
        next(r for r in records if r["factor"] == "gamma_k")["value"] = 0.5
    _copy_catalogue(tmp_path, edit)
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_free_span(tmp_path)


def test_case_criteria_carry_eta_and_screening_still_runs():
    cases = expand_cases(
        pipes=[{"name": "p1", "od_m": 0.3239, "wt_m": 0.0159}],
        span_lengths_m=[20.0], gaps_m=[0.5], current_velocities_ms=[0.5],
        safety_class="high", catalogue=DIRECTORY)
    assert cases[0]["criteria"]["eta"] == {
        "value": 0.25, "source": "DNV-RP-F105 (2006) Table 2-2, safety class high"}
    evaluate_case(cases[0])


# DNV-RP-F105 (February 2006) Table 2-3, p. 18: gamma_f on the natural frequency
# (fn / gamma_f), by free-span type and safety class (low, normal, high).
TABLE_2_3 = {
    "very_well_defined": (1.0, 1.0, 1.0),
    "well_defined": (1.05, 1.1, 1.15),
    "not_well_defined": (1.1, 1.2, 1.3),
}


@pytest.mark.parametrize("span_type", sorted(TABLE_2_3))
@pytest.mark.parametrize("index,safety_class", list(enumerate(("low", "normal", "high"))))
def test_gamma_f_matches_f105_2006_table_2_3(span_type, index, safety_class):
    factor = gamma_f_from_catalogue(safety_class, span_type, DIRECTORY)
    assert factor["value"] == TABLE_2_3[span_type][index]
    assert factor["source"] == (
        f"DNV-RP-F105 (2006) Table 2-3, safety class {safety_class}, "
        f"span type {span_type}")


def test_gamma_f_rows_stay_out_of_the_class_factors():
    assert "gamma_f" not in factors_from_catalogue("normal", DIRECTORY)


def test_unknown_span_type_is_not_established():
    with pytest.raises(ValueError, match="not established"):
        gamma_f_from_catalogue("normal", "measured", DIRECTORY)


def test_catalogue_refuses_gamma_f_without_span_type(tmp_path):
    def edit(records):
        del next(r for r in records if r["factor"] == "gamma_f")["span_type"]
    _copy_catalogue(tmp_path, edit)
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_free_span(tmp_path)


def test_catalogue_refuses_span_type_on_other_factors(tmp_path):
    def edit(records):
        next(r for r in records if r["factor"] == "gamma_k")["span_type"] = "well_defined"
    _copy_catalogue(tmp_path, edit)
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_free_span(tmp_path)


def test_gamma_f_rises_with_uncertainty_and_safety_class():
    """Table 2-3: within a safety class gamma_f does not fall from very well to
    not well defined spans, and within a span type it does not fall with class."""
    grid = [[gamma_f_from_catalogue(c, t, DIRECTORY)["value"] for c in ("low", "normal", "high")]
            for t in ("very_well_defined", "well_defined", "not_well_defined")]
    assert all(a <= b for row in grid for a, b in zip(row, row[1:]))
    assert all(a <= b for col in zip(*grid) for a, b in zip(col, col[1:]))


@pytest.mark.parametrize("factor", ["eta", "gamma_f"])
def test_class_specific_fatigue_rows_reject_all(tmp_path, factor):
    def edit(records):
        next(r for r in records if r["factor"] == factor)["safety_class"] = "all"

    _copy_catalogue(tmp_path, edit)
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_free_span(tmp_path)


@pytest.mark.parametrize("factor", ["eta", "gamma_f"])
def test_conflicting_fatigue_rows_are_rejected(tmp_path, factor):
    def edit(records):
        row = next(r for r in records if r["factor"] == factor)
        other = next(r for r in records if r["factor"] == factor and r["value"] != row["value"])
        records.append(dict(row, id="conflict", value=other["value"]))

    _copy_catalogue(tmp_path, edit)
    with pytest.raises(ValueError, match=factor):
        if factor == "eta":
            factors_from_catalogue("low", tmp_path, include_eta=True)
        else:
            gamma_f_from_catalogue("low", "very_well_defined", tmp_path)


@pytest.mark.parametrize("field", ["safety_class", "span_type"])
def test_selectors_must_be_strings(field):
    import numpy as np

    args = dict(safety_class="normal", span_type="well_defined")
    args[field] = np.array([args[field]])
    with pytest.raises(ValueError, match=field):
        gamma_f_from_catalogue(**args)
    if field == "safety_class":
        with pytest.raises(ValueError, match=field):
            factors_from_catalogue(args[field])


@pytest.mark.parametrize("value", [None, 0, 1, "false", [], float("nan")])
def test_eta_opt_in_requires_a_boolean(value):
    with pytest.raises(ValueError, match="include_eta"):
        factors_from_catalogue(include_eta=value)


@pytest.mark.parametrize("directory", [None, False, ""])
def test_lookup_rejects_invalid_directory(directory):
    with pytest.raises(ValueError, match="directory"):
        gamma_f_from_catalogue("high", "well_defined", directory)
