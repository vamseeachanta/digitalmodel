"""Independent per-cell evidence for fractional-inch shackle sizes.

Text results compare exactly. Numeric results use relative 1e-9 and absolute
1e-12; fractional inches are binary-exact here, requiring no relaxed tolerance.
"""

import importlib.util
import json
from collections import Counter
from fractions import Fraction
from functools import lru_cache
from pathlib import Path
import re

import pytest

from digitalmodel.specialized.rigging.fractional_inch import (
    FractionalInchDimension,
    decimal_inches,
)


HERE = Path(__file__).parent
REPOSITORY = HERE.parents[3]
FIXTURES = (HERE / "fixtures/anchor_shackle_sizes.json",)


@lru_cache(maxsize=None)
def read_live_evidence(source):
    """Use the committed extractor, preserving direct workbook comparison."""
    path = REPOSITORY / source
    if not path.is_file():
        pytest.skip("Source workbook is absent; committed JSON remains testable")
    spec = importlib.util.spec_from_file_location(
        "workbook_evidence_extractor", REPOSITORY / "tests/workbook_evidence.py",
    )
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module.extract_workbook(path)


def formula_cases():
    cases = []
    for path in FIXTURES:
        evidence = json.loads(path.read_text())
        for record in evidence["formulas"]:
            cases.append(pytest.param(
                path, record["sheet"], record["cell"],
                id=f"{path.stem}-{record['sheet']}-{record['cell']}",
            ))
    return cases


def compare_formula(evidence, sheet, address):
    record = next(
        f for f in evidence["formulas"] if (f["sheet"], f["cell"]) == (sheet, address)
    )
    assert sheet == "Sheet1", record
    match = re.fullmatch(r'=(\d+)/(\d+)', record["formula"])
    assert match, record
    numerator, denominator = map(int, match.groups())
    actual = decimal_inches(FractionalInchDimension(numerator, denominator))
    # Independent exact rational arithmetic, then conversion to float.
    expected = float(Fraction(record["formula"][1:]))
    assert_result(actual, expected, record)
    if record["cached_value"] is not None:
        assert_result(actual, record["cached_value"], record)


def assert_result(actual, expected, record):
    if isinstance(expected, (int, float)):
        assert actual == pytest.approx(expected, rel=1e-9, abs=1e-12), record
    else:
        assert actual == expected, record


@pytest.mark.parametrize("fixture,sheet,address", formula_cases())
def test_formulas_from_fixture(fixture, sheet, address):
    compare_formula(json.loads(fixture.read_text()), sheet, address)


@pytest.mark.parametrize("fixture,sheet,address", formula_cases())
def test_formulas_from_workbook(fixture, sheet, address):
    committed = json.loads(fixture.read_text())
    live = read_live_evidence(committed["source"])
    assert live == committed
    compare_formula(live, sheet, address)


@pytest.mark.parametrize("fixture,total,cached", zip(FIXTURES, (4,), (4,)))
def test_formula_inventory(fixture, total, cached):
    evidence = json.loads(fixture.read_text())
    records = evidence["formulas"]
    assert len(records) == total
    assert len({(r["sheet"], r["cell"]) for r in records}) == total
    assert sum(r["cached_value"] is not None for r in records) == cached
    assert Counter(r["sheet"] for r in records) == {
        sheet["sheet"]: sheet["formula_count"]
        for sheet in evidence["sheets"] if sheet["formula_count"]
    }


@pytest.mark.parametrize("denominator", (0, -1, 16.0, True))
def test_invalid_fraction_denominator(denominator):
    with pytest.raises(ValueError, match="denominator_dimensionless"):
        decimal_inches(FractionalInchDimension(3, denominator))


@pytest.mark.parametrize("numerator", (-1, float("nan"), float("inf")))
def test_invalid_fraction_numerator(numerator):
    with pytest.raises(ValueError, match="numerator_in"):
        decimal_inches(FractionalInchDimension(numerator, 16))
