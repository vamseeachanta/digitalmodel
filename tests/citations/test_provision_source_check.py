"""Consistency of the multi-source provision check (#6060).

``docs/standards/code-provision-source-check-structural-fatigue-cp.yaml``
records a verdict per provision. These tests keep the recorded counts equal to
the rows, recompute every arithmetic ``checks`` entry, and pin the review-round
corrections so that a later edit cannot re-promote a row whose evidence is only
a locator, a later edition, a disagreement or the code's own cited source.

Metadata and arithmetic only; no runtime value of the package is asserted.
"""

from __future__ import annotations

import math
from collections import Counter
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest
import yaml

REPO = Path(__file__).resolve().parents[2]
AUDIT = REPO / "docs" / "standards" / "code-provision-source-check-structural-fatigue-cp.yaml"
REGISTER = REPO / "src" / "digitalmodel" / "corrosion_allowance" / "data" / "corrosion_basis_register.yml"
VERDICTS = ("confirmed", "issue", "assumed")
_NAMES = {"sqrt": math.sqrt, "log": math.log, "log10": math.log10, "min": min, "max": max}


def tally(rows) -> dict[str, int]:
    """Count verdicts; refuse a row without an id or with an unknown verdict."""
    counts = Counter()
    for row in rows:
        if not isinstance(row, dict) or not row.get("id"):
            raise ValueError(f"row without id: {row!r}")
        verdict = row.get("verdict")
        if verdict not in VERDICTS:
            raise ValueError(f"{row['id']}: unknown verdict {verdict!r}")
        counts[verdict] += 1
    return {"provisions": sum(counts.values()), **{v: counts[v] for v in VERDICTS}}


def check_counts(counts: dict, rows) -> None:
    """Recorded counts must be plain ints (YAML-written) and equal the tally."""
    bad = {k: v for k, v in counts.items() if type(v) is not int}
    if bad:
        raise TypeError(f"counts must be plain int: {bad!r}")
    expected = tally(rows)
    if counts != expected:
        raise ValueError(f"counts {counts} differ from rows {expected}")


def evaluate(expr: str) -> float:
    """Evaluate a check expression with arithmetic and math names only."""
    value = eval(expr, {"__builtins__": {}}, dict(_NAMES))  # noqa: S307 - repo-owned text
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"non-finite result for {expr!r}")
    return value


class Printed(float):
    """A YAML float that keeps the text it was written as (``1.670`` keeps 3 places)."""

    text: str


class _Loader(yaml.SafeLoader):
    pass


def _printed_float(loader, node):
    value = Printed(loader.construct_yaml_float(node))
    value.text = node.value
    return value


_Loader.add_constructor("tag:yaml.org,2002:float", _printed_float)


def load(text: str):
    """Load YAML with floats that remember their printed decimal places."""
    return yaml.load(text, Loader=_Loader)  # noqa: S506 - SafeLoader subclass


def tolerance(value) -> float:
    """Half a unit in the last printed place of ``value``.

    Floats loaded by :func:`load` use their YAML text, so ``1.670`` gives 0.0005
    and ``1.20e15`` gives 5e12. Integers, including NumPy integers, are exact
    to 0.5. A value that is not finite, or a plain float whose text was lost,
    is refused.
    """
    if isinstance(value, (bool, np.bool_, str)):
        # YAML 1.1 reads 1.20e15 (no exponent sign) as a string: write 1.20e+15
        raise TypeError(f"not a number: {value!r}")
    if isinstance(value, (int, np.integer)):
        return 0.5
    if not isinstance(value, Printed):
        raise TypeError(f"printed text lost for {value!r}; load with load()")
    if not math.isfinite(value):
        raise ValueError(f"non-finite check value {value.text!r}")
    exponent = Decimal(value.text.replace("_", "")).as_tuple().exponent
    return 0.5 * 10.0 ** exponent


def check_matches(c) -> bool:
    """True when the expression rounds to the printed value at its last place."""
    value = c["value"]
    if isinstance(value, float) and not math.isfinite(value):
        return False
    return abs(evaluate(c["expr"]) - float(value)) <= tolerance(value) * (1 + 1e-9)


@pytest.fixture(scope="module")
def audit():
    return load(AUDIT.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def rows(audit):
    return {r["id"]: r for r in audit["provisions"]}


def test_ids_unique(audit):
    ids = [r["id"] for r in audit["provisions"]]
    assert len(ids) == len(set(ids))


def test_meta_counts_match_rows(audit):
    check_counts(audit["meta"]["counts"], audit["provisions"])


def test_issue_rows_name_an_issue_and_others_do_not(audit):
    for row in audit["provisions"]:
        if row["verdict"] == "issue":
            assert str(row.get("issue", "")).startswith("#"), row["id"]
        else:
            assert "issue" not in row, row["id"]


def test_confirmed_rows_have_two_sources(audit):
    for row in audit["provisions"]:
        if row["verdict"] == "confirmed":
            assert len(row["sources"]) >= 2, row["id"]


def test_every_check_recomputes(audit):
    checks = [(r["id"], c) for r in audit["provisions"] for c in r.get("checks", [])]
    assert len(checks) >= 20
    for rid, c in checks:
        assert check_matches(c), (rid, evaluate(c["expr"]), c)


@pytest.mark.parametrize(
    "rid",
    [
        "corrosion.b314.design_factor",
        "corrosion.api570.interval.half_life",
        "corrosion.api570.interval.class2_max",
        "cp.iccp.pt_consumption",
        "cp.iccp.graphite_consumption",
        "cp.iccp.graphite_max_current_density",
        "edition.abs-fpso-fatigue-2010-sn-classes.seawater_cp",
    ],
)
def test_review_round_1_downgrades(rows, rid):
    assert rows[rid]["verdict"] == "assumed"


def test_x_endurance_is_qualified_as_cathodic_protection(rows):
    for rid in ("fatigue.api2a.x", "fatigue.api2a.x_prime"):
        assert "effective cathodic protection" in rows[rid]["finding"]
        assert "unresolved" in rows[rid]["finding"]


def test_horizontal_confirmed_only_as_approximation(rows):
    row = rows["cp.iccp.horizontal"]
    assert row["verdict"] == "confirmed"
    assert "approximation" in row["confirmed_scope"]


def test_attributions(rows):
    assert "Robertson" in rows["structural.plate.perry_robertson_pages"]["finding"]
    titles = " ".join(s["title"] for s in rows["corrosion.rpf101.growth.linear"]["sources"])
    assert "Noor" in titles and "Paik" not in titles


def test_b314_regulatory_note_cites_paragraph_a(rows):
    src = rows["corrosion.b314.design_factor"]["sources"][0]
    assert src["locator"].startswith("195.106(a)")


def test_register_rows_downgraded_with_audit():
    values = yaml.safe_load(REGISTER.read_text(encoding="utf-8"))["values"]
    for key in ("b314.design_factor", "api570.interval.half_life", "api570.interval.class2_max"):
        row = values[key]
        assert "assumed" in row and "source" not in row, key
        assert row["clause_status"] == "to verify", key
    notes = Counter("source" if "source" in v else "assumed" for v in values.values()
                    if v.get("clause_status") == "to verify")
    assert notes == {"source": 3, "assumed": 13}


# -- unusual inputs to the helpers ------------------------------------------------


def test_tally_refuses_missing_verdict_and_missing_id():
    with pytest.raises(ValueError):
        tally([{"id": "a"}])
    with pytest.raises(ValueError):
        tally([{"verdict": "assumed"}])
    with pytest.raises(ValueError):
        tally([{"id": "a", "verdict": float("nan")}])


def test_tally_empty_and_numpy_int_counts():
    empty = {"provisions": 0, "confirmed": 0, "issue": 0, "assumed": 0}
    assert tally([]) == empty
    check_counts(empty, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "provisions": np.int32(0)}, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "issue": float("nan")}, [])
    with pytest.raises(ValueError):
        check_counts(empty, [{"id": "a", "verdict": "issue"}])


def test_evaluate_refuses_nan_and_names():
    with pytest.raises(ValueError):
        evaluate("1e400*0")
    with pytest.raises(NameError):
        evaluate("__import__('os')")
    assert evaluate("min(0.5*12, 10)") == 6.0


# -- printed precision of check values (review round 2, point 3) -----------------


@pytest.mark.parametrize(
    ("expr", "printed"),
    [
        ("10/(1.318e-5*453592.37)", "1.670"),  # 1.672703: right to 2 places, wrong at the 3rd
        ("-0.00046", "-0.00050"),  # 0.00004 off at the printed 5th place
        ("10/(1.32e-5*453592.37)", "1.6701"),  # 1.670169 rounds to 1.6702
    ],
)
def test_check_refuses_wrong_last_printed_digit(expr, printed):
    c = load(f'checks: [{{expr: "{expr}", value: {printed}}}]')["checks"][0]
    assert not check_matches(c)


@pytest.mark.parametrize(
    ("expr", "printed"),
    [
        ("10/(1.32e-5*453592.37)", "1.670"),
        ("-0.000504", "-0.00050"),
        ("1.2e15+3e12", "1.20e+15"),
        ("6", "6"),
    ],
)
def test_check_accepts_value_within_half_last_printed_digit(expr, printed):
    c = load(f'checks: [{{expr: "{expr}", value: {printed}}}]')["checks"][0]
    assert check_matches(c)


def test_check_refuses_nan_missing_value_and_numpy_int():
    assert not check_matches(load('checks: [{expr: "1", value: .nan}]')["checks"][0])
    with pytest.raises(KeyError):
        check_matches(load('checks: [{expr: "1"}]')["checks"][0])
    assert check_matches({"expr": "6", "value": np.int32(6)})
    assert not check_matches({"expr": "7", "value": np.int32(6)})


def test_tolerance_uses_printed_places_and_refuses_lost_text():
    c = load("v: [1.670, -0.00050, 1.20e+15, 6]")["v"]
    assert [tolerance(v) for v in c] == pytest.approx([5e-4, 5e-6, 5e12, 0.5])
    assert tolerance(np.int32(6)) == 0.5
    with pytest.raises(TypeError):
        tolerance(1.67)  # plain float: printed places unknown
    with pytest.raises(TypeError):
        tolerance(True)
    with pytest.raises(TypeError):
        tolerance(load("v: 1.20e15")["v"])  # YAML 1.1 string, not a float
    with pytest.raises(ValueError):
        tolerance(load("v: .nan")["v"])
