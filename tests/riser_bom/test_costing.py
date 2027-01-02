# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Synthetic arithmetic only; no procurement records are used."""

from dataclasses import replace
import datetime
from decimal import ROUND_DOWN, Context, Decimal, Overflow, localcontext
from fractions import Fraction
import sys

import numpy as np
import pytest

from digitalmodel.citations import Citation, CitationResolutionError
from digitalmodel.riser_bom import Configuration, CostBasis, Rate, cost_bom
from digitalmodel.riser_bom.costing import number


CITATION = Citation(
    code_id="SYNTHETIC-BOM",
    publisher="Synthetic fixture",
    revision="1",
    section="Invented arithmetic",
    source_sibling="generic",
    wiki_path="wikis/engineering/concepts/synthetic-bom.md",
)


def cited_root(tmp_path):
    page = tmp_path / CITATION.wiki_path
    page.parent.mkdir(parents=True)
    page.write_text(
        "---\ncode_id: SYNTHETIC-BOM\npublisher: Synthetic fixture\nrevision: 1\n---\n"
        "Invented arithmetic, no real cost basis.\n",
        encoding="utf-8",
        newline="\n",
    )
    return tmp_path


def configuration(**changes):
    values = dict(
        riser_length_m="25",
        joint_length_m="10",
        coated_length_m="25",
        buoyancy_module_count=4,
        ancillary_count=2,
        installation_days="1.5",
        citation=CITATION,
    )
    return Configuration(**(values | changes))


def basis():
    # Values are consecutive small primes, deliberately invented for arithmetic.
    return CostBasis(
        currency="TEST",
        revision="1",
        data_kind="synthetic",
        rates=(
            Rate("riser_joints", "joint", "2", CITATION),
            Rate("coating", "m", "3", CITATION),
            Rate("buoyancy_modules", "module", "5", CITATION),
            Rate("ancillaries", "item", "7", CITATION),
            Rate("installation_spread", "day", "11", CITATION),
        ),
    )


@pytest.mark.parametrize("trap", [False, True])
def test_cost_ignores_caller_exponent_limit(tmp_path, trap):
    with localcontext(Emax=1, rounding=ROUND_DOWN) as ctx:
        ctx.traps[Overflow] = trap
        result = cost_bom(configuration(), basis(), citation_root=cited_root(tmp_path))
    assert result["total"] == "131.5"  # 6 + 75 + 20 + 14 + 16.5


def test_configuration_rolls_up_all_five_categories(tmp_path):
    """Hand calculation: ceil(25/10)*2 + 25*3 + 4*5 + 2*7 + 1.5*11.

    Three whole joints cost 6; coating 75; buoyancy 20; ancillaries 14;
    installation 16.5. Addition gives 131.5 TEST units. All inputs invented.
    """
    result = cost_bom(configuration(), basis(), citation_root=cited_root(tmp_path))
    assert result["total"] == "131.5"
    assert result["currency"] == "TEST"
    assert result["data_kind"] == "synthetic"
    assert [row["subtotal"] for row in result["breakdown"]] == [
        "6",
        "75",
        "20",
        "14",
        "16.5",
    ]
    assert Decimal(result["breakdown"][0]["quantity"]) == 3
    assert len(result["citations"]) == 6


@pytest.mark.parametrize(
    "field,value",
    [
        ("riser_length_m", "0"),
        ("riser_length_m", "-1"),
        ("riser_length_m", "NaN"),
        ("riser_length_m", "Infinity"),
        ("joint_length_m", "0"),
        ("joint_length_m", "-1"),
        ("coated_length_m", "26"),
        ("coated_length_m", "-1"),
        ("buoyancy_module_count", "1.5"),
        ("buoyancy_module_count", "-1"),
        ("buoyancy_module_count", True),
        ("buoyancy_module_count", False),
        ("buoyancy_module_count", None),
        ("buoyancy_module_count", "NaN"),
        ("buoyancy_module_count", "Infinity"),
        ("ancillary_count", "0.5"),
        ("installation_days", "-1"),
        ("installation_days", True),
        ("installation_days", None),
    ],
)
def test_invalid_quantity_fails_closed(tmp_path, field, value):
    with pytest.raises(ValueError):
        cost_bom(
            configuration(**{field: value}), basis(), citation_root=cited_root(tmp_path)
        )


def test_missing_quantity_citation_fails_closed(tmp_path):
    with pytest.raises(ValueError, match="Citation"):
        cost_bom(
            configuration(citation=None), basis(), citation_root=cited_root(tmp_path)
        )


def test_missing_page_fails_at_calculation(tmp_path):
    with pytest.raises(CitationResolutionError, match="page_missing"):
        cost_bom(configuration(), basis(), citation_root=tmp_path)


def test_mismatched_citation_revision_fails_at_calculation(tmp_path):
    root = cited_root(tmp_path)
    changed = replace(CITATION, revision="other")
    with pytest.raises(CitationResolutionError, match="frontmatter_mismatch:revision"):
        cost_bom(configuration(citation=changed), basis(), citation_root=root)


def test_zero_quantity_does_not_hide_uncited_rate(tmp_path):
    rates = list(basis().rates)
    rates[3] = replace(rates[3], citation=None)
    with pytest.raises(ValueError, match="Citation"):
        cost_bom(
            configuration(ancillary_count=0),
            replace(basis(), rates=tuple(rates)),
            citation_root=cited_root(tmp_path),
        )


def test_zero_module_count_still_checks_citations_first(tmp_path):
    rates = list(basis().rates)
    rates[2] = replace(rates[2], citation=None)
    with pytest.raises(ValueError, match="Citation"):
        cost_bom(
            configuration(buoyancy_module_count=0),
            replace(basis(), rates=tuple(rates)),
            citation_root=cited_root(tmp_path),
        )


@pytest.mark.parametrize("count", [0, 0.0, "0", "0.0", "-0", "0E+3", Decimal(0)])
def test_lazy_wave_rejects_zero_buoyancy_module_count(tmp_path, count):
    with pytest.raises(ValueError, match="buoyancy_module_count.*positive"):
        cost_bom(
            configuration(buoyancy_module_count=count),
            basis(),
            citation_root=cited_root(tmp_path),
        )


@pytest.mark.parametrize("count", [1, "1"])
def test_one_buoyancy_module_is_costed(tmp_path, count):
    """Hand sum: 3*2 + 25*3 + 1*5 + 2*7 + 1.5*11 = 116.5 TEST."""
    result = cost_bom(
        configuration(buoyancy_module_count=count),
        basis(),
        citation_root=cited_root(tmp_path),
    )
    assert Decimal(result["breakdown"][2]["quantity"]) == 1
    assert Decimal(result["breakdown"][2]["subtotal"]) == 5
    assert Decimal(result["total"]) == Decimal("116.5")


@pytest.mark.parametrize(
    "change", ["missing", "duplicate", "unknown", "wrong_unit", "negative", "nan"]
)
def test_invalid_rate_schedule_rejected(tmp_path, change):
    rates = list(basis().rates)
    if change == "missing":
        rates.pop()
    elif change == "duplicate":
        rates.append(rates[0])
    elif change == "unknown":
        rates[0] = replace(rates[0], component="unknown")
    elif change == "wrong_unit":
        rates[0] = replace(rates[0], unit="m")
    else:
        rates[0] = replace(rates[0], value="-1" if change == "negative" else "NaN")
    with pytest.raises(ValueError):
        cost_bom(
            configuration(),
            replace(basis(), rates=tuple(rates)),
            citation_root=cited_root(tmp_path),
        )


def test_configuration_change_has_visible_buoyancy_cost_consequence(tmp_path):
    """Hand difference: (6 - 4) modules * 5 TEST/module = 10 TEST."""
    root = cited_root(tmp_path)
    original = cost_bom(configuration(), basis(), citation_root=root)
    changed = cost_bom(
        configuration(buoyancy_module_count=6), basis(), citation_root=root
    )
    assert Decimal(changed["total"]) - Decimal(original["total"]) == 10
    assert changed["breakdown"][0:2] == original["breakdown"][0:2]
    assert changed["breakdown"][3:] == original["breakdown"][3:]


def test_exact_joint_multiple_does_not_purchase_extra_joint(tmp_path):
    """Hand sum: 2*2 + 20*3 + 4*5 + 2*7 + 1.5*11 = 114.5."""
    result = cost_bom(
        configuration(riser_length_m="20", coated_length_m="20"),
        basis(),
        citation_root=cited_root(tmp_path),
    )
    assert result["total"] == "114.5"


def test_decimal_arithmetic_is_independent_of_callers_precision(tmp_path):
    """Hand product: 1.5 days * 0.1 TEST/day = 0.15; total = 115.15."""
    from decimal import localcontext

    rates = list(basis().rates)
    rates[-1] = replace(rates[-1], value="0.1")
    with localcontext() as context:
        context.prec = 2
        result = cost_bom(
            configuration(),
            replace(basis(), rates=tuple(rates)),
            citation_root=cited_root(tmp_path),
        )
    assert result["total"] == "115.15"


def test_fixture_values_have_only_invented_provenance():
    """The public schedule is the first five primes, in TEST currency only.

    This checks provenance and the exact artificial schedule, not an impossible
    numerical comparison against undisclosed private procurement records.
    """
    fixture = basis()
    assert fixture.data_kind == "synthetic"
    assert fixture.currency == "TEST"
    assert [rate.value for rate in fixture.rates] == ["2", "3", "5", "7", "11"]
    assert all(rate.citation.code_id == "SYNTHETIC-BOM" for rate in fixture.rates)


def test_joint_ceiling_retains_remainder_at_large_magnitude(tmp_path):
    """For L=10**60+1 and joint length=10**60, two joints are required."""
    length = str(10**60 + 1)
    result = cost_bom(
        configuration(riser_length_m=length, joint_length_m=str(10**60)),
        basis(),
        citation_root=cited_root(tmp_path),
    )
    assert result["breakdown"][0]["quantity"] == "2"


@pytest.mark.parametrize(
    "field, value",
    [
        ("riser_length_m", "1E+400"),
        ("joint_length_m", "1E-400"),
        ("coated_length_m", "1E-400"),
        ("installation_days", "1E+400"),
        ("ancillary_count", "1E+400"),
    ],
)
def test_quantity_beyond_float_range_fails_closed(tmp_path, field, value):
    """Finding F1: a decimal outside the float range is refused.

    Before the fix such values were costed exactly, and an exponent such as
    1E+1000000 made the whole-joint ceiling build a million-digit integer
    (13 s measured; 1E+10000000 ran past 47 s).
    """
    with pytest.raises(ValueError, match="representable"):
        cost_bom(
            configuration(**{field: value}), basis(), citation_root=cited_root(tmp_path)
        )


def test_rate_beyond_float_range_fails_closed(tmp_path):
    """Finding F1 applies to rate values as well as quantities."""
    rates = list(basis().rates)
    rates[0] = replace(rates[0], value="1E+400")
    with pytest.raises(ValueError, match="representable"):
        cost_bom(
            configuration(),
            replace(basis(), rates=tuple(rates)),
            citation_root=cited_root(tmp_path),
        )


# After-merge read of #8018, point 1: float(Decimal) rounds inward, so the
# endpoints are compared exactly. 2**-1074 = 4.9406564584124654417...e-324 and
# (2 - 2**-52) * 2**1023 = 1.7976931348623157081...e308.
_MIN = Decimal(5e-324)
_MAX = Decimal(sys.float_info.max)


def _beside(value, direction):
    with localcontext(Context(prec=400)) as context:
        return str(context.next_plus(value) if direction > 0 else context.next_minus(value))


@pytest.mark.parametrize(
    "value",
    [
        "3e-324",  # float() gives 5e-324, below 2**-1074
        "4.9406564584124654e-324",  # 17 digits, still below 2**-1074
        _beside(_MIN, -1),
        "1.7976931348623158e308",  # float() gives the largest float
        _beside(_MAX, +1),
        "-3e-324",
        "-1.7976931348623158e308",
    ],
    ids=["3e-324", "17-digit-min-below", "exact-min-minus", "1.7976931348623158e308",
         "exact-max-plus", "-3e-324", "-1.7976931348623158e308"],
)
@pytest.mark.parametrize("positive", [False, True])
def test_number_refuses_values_just_outside_float_range(value, positive):
    with pytest.raises(ValueError, match="representable"):
        number(value, "x", positive=positive)


@pytest.mark.parametrize(
    "value",
    [str(_MIN), _beside(_MIN, +1), "4.9406564584124655e-324", "5e-324",
     str(_MAX), _beside(_MAX, -1), "1.7976931348623157e308",
     5e-324, sys.float_info.max, np.float64(5e-324), np.float64(sys.float_info.max)],
    ids=["exact-min", "exact-min-plus", "17-digit-min-above", "5e-324", "exact-max",
         "exact-max-minus", "1.7976931348623157e308", "float-min", "float-max",
         "np-min", "np-max"],
)
@pytest.mark.parametrize("positive", [False, True])
def test_number_accepts_float_endpoints_and_inner_neighbours(value, positive):
    assert number(value, "x", positive=positive) == Decimal(str(value))


@pytest.mark.parametrize("value", ["0", "0.0", "-0", 0, 0.0, np.int64(0), Decimal("0E-10")])
def test_number_zero_only_for_nonnegative_fields(value):
    assert number(value, "x") == 0
    with pytest.raises(ValueError, match="x must be finite and positive"):
        number(value, "x", positive=True)


def test_sub_float_installation_days_no_longer_costs(tmp_path):
    """Review example: 3e-324 days gave a total 3.3e-323 TEST too high (11 * 3e-324)."""
    with pytest.raises(ValueError, match="installation_days must be representable"):
        cost_bom(configuration(installation_days="3e-324"), basis(),
                 citation_root=cited_root(tmp_path))


@pytest.mark.parametrize(
    "value",
    [
        True, False, np.bool_(True), None, float("nan"), np.float64("nan"), "nan",
        "NaN", "sNaN", float("inf"), "-Infinity", -1, "-0.5", np.int64(-1),
        np.timedelta64(5, "s"), np.timedelta64(5), datetime.timedelta(days=1),
        datetime.datetime(2026, 1, 1), datetime.date(2026, 1, 1),
        np.datetime64("2026-01-01"), 1 + 0j, np.complex128(1), np.ma.masked,
        np.ma.masked_array(5, mask=True), np.ma.masked_array([5], mask=[True]),
        [5], "", " ", "1,5", "1_", "_1", "1__0", "5 m", b"5", Fraction(1, 3),
        10**400,
    ],
    ids=repr,
)
@pytest.mark.parametrize("positive", [False, True])
def test_number_refuses_inputs_outside_domain(value, positive):
    with pytest.raises(ValueError, match="x "):
        number(value, "x", positive=positive)


@pytest.mark.parametrize(
    "value, expected",
    [(np.int64(7), "7"), (np.int32(7), "7"), (np.uint8(7), "7"), (np.float64(2.5), "2.5"),
     (np.array(3), "3"), (Decimal("1.5"), "1.5"), (7, "7"), ("25", "25")],
    ids=repr,
)
def test_number_accepts_numpy_and_decimal_scalars(value, expected):
    assert number(value, "x", positive=True) == Decimal(expected)


@pytest.mark.parametrize("field", ["riser_length_m", "installation_days", "ancillary_count"])
def test_missing_quantity_is_refused(tmp_path, field):
    with pytest.raises(ValueError, match=field):
        cost_bom(configuration(**{field: None}), basis(), citation_root=cited_root(tmp_path))
