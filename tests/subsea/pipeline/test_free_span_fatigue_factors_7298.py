"""Free-span fatigue criteria eta and gamma_f from data/free_span (#7298).

DNV-RP-F105 (February 2006), p. 18, read from the public PDF on 2026-12-26:
Table 2-2 eta (allowable damage) 1.0, 0.5 and 0.25 for safety classes low,
normal and high; Table 2-3 gamma_f (natural frequency) by free-span type:
very well defined 1.0, 1.0, 1.0; well defined 1.05, 1.1, 1.15; not well
defined 1.1, 1.2, 1.3.
"""
import json
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues
from digitalmodel.subsea.pipeline.free_span.span_cases import (
    NOT_ESTABLISHED,
    SPAN_TYPES,
    factors_from_catalogue,
    fatigue_criteria_from_catalogue,
)

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/free_span"

TABLE_2_3 = {
    "very_well_defined": {"low": 1.0, "normal": 1.0, "high": 1.0},
    "well_defined": {"low": 1.05, "normal": 1.1, "high": 1.15},
    "not_well_defined": {"low": 1.1, "normal": 1.2, "high": 1.3},
}
ETA = {"low": 1.0, "normal": 0.5, "high": 0.25}


@pytest.mark.parametrize("safety_class", ["low", "normal", "high"])
@pytest.mark.parametrize("span_type", list(TABLE_2_3))
def test_eta_and_gamma_f_match_f105_2006_tables(safety_class, span_type):
    criteria = fatigue_criteria_from_catalogue(safety_class, span_type, DIRECTORY)
    assert criteria["eta"]["value"] == ETA[safety_class]
    assert criteria["eta"]["source"] == (
        f"DNV-RP-F105 (2006) Table 2-2, safety class {safety_class}")
    assert criteria["gamma_f"]["value"] == TABLE_2_3[span_type][safety_class]
    assert criteria["gamma_f"]["source"] == (
        f"DNV-RP-F105 (2006) Table 2-3, safety class {safety_class}, "
        f"span type {span_type}")


def test_span_types_are_the_three_table_2_3_rows():
    assert SPAN_TYPES == ("very_well_defined", "well_defined", "not_well_defined")


def test_eta_falls_and_gamma_f_rises_with_safety_class():
    classes = ("low", "normal", "high")
    etas = [fatigue_criteria_from_catalogue(c, "well_defined", DIRECTORY)["eta"]["value"]
            for c in classes]
    assert etas == sorted(etas, reverse=True)
    for span_type in ("well_defined", "not_well_defined"):
        values = [fatigue_criteria_from_catalogue(c, span_type, DIRECTORY)["gamma_f"]["value"]
                  for c in classes]
        assert values == sorted(values) and len(set(values)) == 3


def test_screening_factors_are_unchanged_by_the_new_rows():
    factors = factors_from_catalogue("normal", DIRECTORY)
    assert set(factors) == {"gamma_IL", "gamma_CF", "gamma_on_IL", "gamma_on_CF",
                            "gamma_k", "gamma_s"}


def test_table_2_3_citation_carries_page_locator():
    sources = yaml.safe_load((DIRECTORY / "sources.yml").read_text(encoding="utf-8"))
    citation = sources["citations"]["dnv-rp-f105-2006-table-2-3"]
    assert citation["table"] == "Table 2-3"
    assert citation["page"].startswith("p. 18")
    assert "free-span types in Sec. 2.6.3" in citation["page"]


@pytest.mark.parametrize(("safety_class", "span_type"),
                         [("medium", "well_defined"), ("normal", "measured")])
def test_unknown_class_or_span_type_is_not_established(safety_class, span_type):
    with pytest.raises(ValueError, match=NOT_ESTABLISHED):
        fatigue_criteria_from_catalogue(safety_class, span_type, DIRECTORY)


def _copy(tmp_path, edit):
    for name in ("schema.json", "sources.yml"):
        (tmp_path / name).write_text((DIRECTORY / name).read_text(encoding="utf-8"),
                                     encoding="utf-8")
    data = json.loads((DIRECTORY / "data.json").read_text(encoding="utf-8"))
    edit(data["records"])
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")
    return tmp_path


def _first(records, factor):
    return next(r for r in records if r["factor"] == factor)


@pytest.mark.parametrize("value", [0.0, 1.5])
def test_catalogue_refuses_an_eta_outside_zero_to_one(tmp_path, value):
    directory = _copy(tmp_path, lambda rows: _first(rows, "eta").update(value=value))
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_free_span(directory)


def test_catalogue_refuses_a_gamma_f_below_one(tmp_path):
    directory = _copy(tmp_path, lambda rows: _first(rows, "gamma_f").update(value=0.95))
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_free_span(directory)


def test_catalogue_refuses_a_gamma_f_without_span_type(tmp_path):
    directory = _copy(tmp_path, lambda rows: _first(rows, "gamma_f").pop("span_type"))
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_free_span(directory)


def test_catalogue_refuses_a_span_type_on_another_factor(tmp_path):
    directory = _copy(
        tmp_path, lambda rows: _first(rows, "gamma_k").update(span_type="well_defined"))
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_free_span(directory)
