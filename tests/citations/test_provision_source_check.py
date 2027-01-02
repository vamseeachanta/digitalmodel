"""Consistency of the multi-source provision check (#6060).

``docs/standards/code-provision-source-check-structural-fatigue-cp.yaml``
records a verdict per provision. These tests keep the recorded counts equal to
the rows, recompute every arithmetic ``checks`` entry, and pin the review-round
corrections so that a later edit cannot re-promote a row whose evidence is only
a locator, a later edition, a disagreement or the code's own cited source.

Metadata and arithmetic only; no runtime value of the package is asserted.
"""

from __future__ import annotations

import ast
import math
import operator
import re
from collections import Counter
from copy import deepcopy
from decimal import ROUND_HALF_UP, Decimal, DecimalException, localcontext
from pathlib import Path

import numpy as np
import pytest
import yaml

REPO = Path(__file__).resolve().parents[2]
AUDIT = REPO / "docs" / "standards" / "code-provision-source-check-structural-fatigue-cp.yaml"
REGISTER = REPO / "src" / "digitalmodel" / "corrosion_allowance" / "data" / "corrosion_basis_register.yml"
VERDICTS = ("confirmed", "issue", "assumed")
_NAMES = {"sqrt": Decimal.sqrt, "log": Decimal.ln, "log10": Decimal.log10, "min": min, "max": max}
_BINARY = {ast.Add: operator.add, ast.Sub: operator.sub, ast.Mult: operator.mul,
           ast.Div: operator.truediv, ast.Pow: operator.pow}


def _text(value):
    return isinstance(value, str) and bool(value.strip())


def tally(rows) -> dict[str, int]:
    """Count verdicts; refuse a row without an id or with an unknown verdict."""
    if not isinstance(rows, list):
        raise TypeError("provisions must be a list")
    counts = Counter()
    for row in rows:
        if not isinstance(row, dict) or not _text(row.get("id")):
            raise ValueError(f"row without id: {row!r}")
        verdict = row.get("verdict")
        if not isinstance(verdict, str) or verdict not in VERDICTS:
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


def evaluate(expr: str) -> Decimal:
    """Read decimal operands as written and evaluate only the audit arithmetic."""
    if not _text(expr):
        raise ValueError("expected an arithmetic expression")

    def visit(node):
        value = compute(node)
        if not math.isfinite(value):
            raise ValueError(f"non-finite operand in {expr!r}")
        return value

    def compute(node):
        if isinstance(node, ast.Constant) and type(node.value) in (int, float):
            return Decimal(ast.get_source_segment(expr, node))
        if isinstance(node, ast.UnaryOp) and isinstance(node.op, (ast.UAdd, ast.USub)):
            value = visit(node.operand)
            return -value if isinstance(node.op, ast.USub) else value
        if isinstance(node, ast.BinOp) and type(node.op) in _BINARY:
            return _BINARY[type(node.op)](visit(node.left), visit(node.right))
        if isinstance(node, ast.Call) and isinstance(node.func, ast.Name) and not node.keywords:
            if node.func.id not in _NAMES:
                raise NameError(f"unknown function {node.func.id}")
            return _NAMES[node.func.id](*(visit(arg) for arg in node.args))
        raise ValueError(f"unsupported arithmetic in {expr!r}")

    with localcontext() as ctx:
        ctx.prec = max(64, 2 * len(expr))
        ctx.Emax = 308
        try:
            return visit(ast.parse(expr, mode="eval").body)
        except (DecimalException, SyntaxError) as exc:
            raise ValueError(f"invalid arithmetic in {expr!r}") from exc


class Printed(float):
    """A YAML float that keeps the text it was written as (``1.670`` keeps 3 places)."""

    text: str


class _Loader(yaml.SafeLoader):
    def construct_mapping(self, node, deep=False):
        mapping = super().construct_mapping(node, deep)
        if len(mapping) != len(node.value):
            raise ValueError(f"duplicate YAML key at {node.start_mark}")
        return mapping


def _printed_float(loader, node):
    value = Printed(loader.construct_yaml_float(node))
    value.text = node.value
    return value


_Loader.add_constructor("tag:yaml.org,2002:float", _printed_float)


def load(text: str):
    """Load YAML with floats that remember their printed decimal places."""
    return yaml.load(text, Loader=_Loader)  # noqa: S506 - SafeLoader subclass


def printed(value) -> Decimal:
    """The decimal exactly as printed: YAML text for floats, exact for integers.

    Floats loaded by :func:`load` keep their YAML text, so ``1.670`` gives
    Decimal("1.670") with three places and ``1.20e+15`` gives places of 1e13.
    Integers, including NumPy integers, are exact. A value that is not finite,
    a bool or string, or a plain float whose text was lost, is refused.
    """
    if isinstance(value, (bool, np.bool_, str)):
        # YAML 1.1 reads 1.20e15 (no exponent sign) as a string: write 1.20e+15
        raise TypeError(f"not a number: {value!r}")
    if isinstance(value, (int, np.integer)):
        return Decimal(int(value))
    if not isinstance(value, Printed):
        raise TypeError(f"printed text lost for {value!r}; load with load()")
    if not math.isfinite(value):
        raise ValueError(f"non-finite check value {value.text!r}")
    return Decimal(value.text.replace("_", ""))


def rounded(result: Decimal | float, place: Decimal) -> Decimal:
    """Round once at the printed place, with ties away from zero."""
    if type(result) not in (Decimal, int, float) or not isinstance(place, Decimal):
        raise TypeError("expected a numeric result and decimal place")
    value = Decimal(str(result))
    if not value.is_finite() or not place.is_finite():
        raise ValueError("rounding requires finite numbers")
    with localcontext() as ctx:
        ctx.prec = max(ctx.prec, value.adjusted() - place.as_tuple().exponent + 2)
        return value.quantize(place, rounding=ROUND_HALF_UP)


def check_matches(c) -> bool:
    """True when the expression, rounded once to the printed place, equals the printed value."""
    value = c["value"]
    if isinstance(value, float) and not math.isfinite(value):
        return False
    target = printed(value)
    return rounded(evaluate(c["expr"]), target) == target


@pytest.fixture(scope="module")
def audit():
    return load(AUDIT.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def rows(audit):
    tally(audit["provisions"])
    return {r["id"]: r for r in audit["provisions"]}


def test_ids_unique(audit):
    ids = [r["id"] for r in audit["provisions"]]
    assert len(ids) == len(set(ids))


def test_meta_counts_match_rows(audit):
    check_counts(audit["meta"]["counts"], audit["provisions"])


def test_issue_rows_name_an_issue_and_others_do_not(audit):
    for row in audit["provisions"]:
        if row["verdict"] == "issue":
            assert re.fullmatch(r"#[1-9][0-9]*", str(row.get("issue", ""))), row["id"]
        else:
            assert "issue" not in row, row["id"]


def test_confirmed_rows_have_two_sources(audit):
    for row in audit["provisions"]:
        if row["verdict"] == "confirmed":
            urls = set()
            for source in row["sources"]:
                assert isinstance(source, dict), row["id"]
                for field in ("url", "locator", "value"):
                    assert _text(source.get(field)), (row["id"], field)
                urls.add(source["url"].strip().split("#")[0].rstrip("/"))
            assert len(urls) >= 2, row["id"]


def test_every_check_recomputes(audit):
    checks = [(r["id"], c) for r in audit["provisions"] for c in r.get("checks", [])]
    # Exact, so deleting one check while adding another elsewhere still fails.
    assert len(checks) == 42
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


def register_note(key: str, row: dict) -> str:
    """Kind of the single note on a "to verify" register row: source or assumed.

    Exactly one of ``source`` and ``assumed`` must be present, as nonempty text.
    """
    if not isinstance(row, dict):
        raise ValueError(f"{key}: register row must be a mapping, got {row!r}")
    notes = {k: row[k] for k in ("source", "assumed") if k in row}
    if len(notes) != 1:
        raise ValueError(f"{key}: needs exactly one of source/assumed, has {sorted(notes)}")
    (kind, text), = notes.items()
    if not isinstance(text, str) or not text.strip():
        raise ValueError(f"{key}: empty {kind} note")
    return kind


def register_note_counts(values: dict) -> Counter:
    for k, v in values.items():
        if not isinstance(v, dict):
            raise ValueError(f"{k}: register row must be a mapping, got {v!r}")
    return Counter(register_note(k, v) for k, v in values.items()
                   if v.get("clause_status") == "to verify")


def test_register_rows_downgraded_with_audit():
    values = load(REGISTER.read_text(encoding="utf-8"))["values"]
    for key in ("b314.design_factor", "api570.interval.half_life", "api570.interval.class2_max"):
        row = values[key]
        assert "assumed" in row and "source" not in row, key
        assert row["clause_status"] == "to verify", key
    assert register_note_counts(values) == {"source": 3, "assumed": 13}


def test_register_refuses_deleted_note():
    """Review round 3, point 1: deleting one note line must fail, not count as assumed."""
    lines = REGISTER.read_text(encoding="utf-8").splitlines(keepends=True)
    start = lines.index("  rpf101.growth.linear:\n")
    hit = next(i for i in range(start, len(lines)) if lines[i].startswith("    assumed: "))
    values = load("".join(lines[:hit] + lines[hit + 1:]))["values"]
    with pytest.raises(ValueError, match="rpf101.growth.linear"):
        register_note_counts(values)


@pytest.mark.parametrize(
    "row",
    [
        {"clause_status": "to verify"},
        {"clause_status": "to verify", "assumed": ""},
        {"clause_status": "to verify", "assumed": "   "},
        {"clause_status": "to verify", "assumed": None},
        {"clause_status": "to verify", "assumed": float("nan")},
        {"clause_status": "to verify", "source": "x", "assumed": "y"},
    ],
)
def test_register_note_refuses_missing_blank_or_double(row):
    with pytest.raises(ValueError):
        register_note("k", row)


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


def test_printed_keeps_places_and_refuses_lost_text():
    c = load("v: [1.670, -0.00050, 1.20e+15, 6]")["v"]
    assert [printed(v).as_tuple().exponent for v in c] == [-3, -5, 13, 0]
    assert printed(np.int32(6)) == 6
    with pytest.raises(TypeError):
        printed(1.67)  # plain float: printed places unknown
    with pytest.raises(TypeError):
        printed(True)
    with pytest.raises(TypeError):
        printed(load("v: 1.20e15")["v"])  # YAML 1.1 string, not a float
    with pytest.raises(ValueError):
        printed(load("v: .nan")["v"])


# Review round 3, point 2: one rounding at the printed place, ties away from
# zero; both sides of the midpoint 1.6705 and its exact tie.
@pytest.mark.parametrize(
    ("expr", "printed_text", "expected"),
    [
        ("1.6705000000004", "1.670", False),  # just above the midpoint: 1.671
        ("1.6705000000004", "1.671", True),
        ("1.6704999999996", "1.670", True),  # just below: 1.670
        ("1.6704999999996", "1.671", False),
        ("1.6705", "1.671", True),  # exact tie, away from zero
        ("1.6705", "1.670", False),
        ("-1.6705", "-1.671", True),
        ("-1.6705", "-1.670", False),
        ("6.5", "7", True),
        ("6.5", "6", False),
        ("1.205e15", "1.21e+15", True),
        ("1.2049999e15", "1.21e+15", False),
    ],
)
def test_check_rounds_once_at_the_midpoint(expr, printed_text, expected):
    c = load(f'checks: [{{expr: "{expr}", value: {printed_text}}}]')["checks"][0]
    assert check_matches(c) is expected


@pytest.mark.parametrize("bad", [float("nan"), True, -1, 10**100, "   "])
def test_tally_refuses_nontext_or_blank_id(bad):
    with pytest.raises(ValueError):
        tally([{"id": bad, "verdict": "confirmed"}])


@pytest.mark.parametrize("bad", ["", {}])
def test_empty_nonlist_cannot_stand_for_zero_provisions(bad):
    with pytest.raises(TypeError):
        tally(bad)


@pytest.mark.parametrize(
    "expr", ["True", "'1'", "1 < 2", "1 + False", "min(1, 1e400)", "1/1e400",
             "max(1, log(0))", "min(0, 1e308*1.8)"],
)
def test_evaluate_refuses_non_arithmetic_and_nonfinite_operands(expr):
    with pytest.raises(ValueError):
        evaluate(expr)


@pytest.mark.parametrize(("expr", "incorrect"), [
    ("0.5*(1-0.33)", "0.33"),
    ("-0.5*(1-0.33)", "-0.33"),
    ("1.67049999999999999", "1.671"),
    ("9007199254740993", "9007199254740992"),
])
def test_expression_does_not_round_before_comparison(expr, incorrect):
    assert not check_matches({"expr": expr, "value": load(incorrect)})


def test_large_finite_check_and_nonfinite_rounding():
    assert check_matches({"expr": "10**100", "value": 10**100})
    with pytest.raises(ValueError):
        rounded(float("nan"), Decimal("0.1"))


@pytest.mark.parametrize("text", ["value: 9\nvalue: 1", "source: one\nsource: two"])
def test_duplicate_yaml_fields_cannot_hide_a_value_or_note(text):
    with pytest.raises(ValueError, match="duplicate"):
        load(text)


def test_reject_empty_issue_and_repeated_or_missing_sources():
    row = {"id": "a", "verdict": "issue", "issue": "#"}
    with pytest.raises(AssertionError):
        test_issue_rows_name_an_issue_and_others_do_not({"provisions": [row]})
    source = {"url": "https://example.org/a", "locator": "p. 1", "value": "1"}
    for other in [source, None, {**source, "url": " "}, {**source, "url": source["url"] + "#page=2"}]:
        row = {"id": "a", "verdict": "confirmed", "sources": [source, other]}
        with pytest.raises(AssertionError):
            test_confirmed_rows_have_two_sources({"provisions": [row]})


def test_historical_verdicts_identify_the_reviewed_revision_and_followups(audit, rows):
    assert audit["meta"]["revision"] == "b19f094ba19d358e49f4bddbb8b5c26e0b3e75c2"
    fixes = {"#6021": "#6136", "#6023": "#6131", "#6024": "#6137",
             "#6025": "#6127", "#5789": "#5897"}
    for row in rows.values():
        if row["verdict"] == "issue":
            assert fixes[row["issue"]] in row["followup"], row["id"]


def test_api_2a_reference_stresses_and_category_names(rows):
    for key, stress in [("x", "100 MPa"), ("x_prime", "79 MPa")]:
        assert stress in rows["fatigue.api2a." + key]["sources"][1]["value"]
    finding = rows["fatigue.api2a.x_prime"]["finding"]
    assert "11.4 ksi" in finding and "origin of 10.3 is not established" in finding
    assert "standalone K" in rows["fatigue.api2a.e_et_k_k2"]["finding"]


def test_c203_distinguishes_result_edition_from_layout(rows):
    from digitalmodel.fatigue.c203_editions import DNV_RP_C203_RESULT_EDITION

    provision = rows["edition.dnv-rp-c203-2011-sn-tables"]["provision"]
    assert f"records labelled {DNV_RP_C203_RESULT_EDITION}" in provision


def test_neqsim_source_revision(rows):
    source, = rows["cp.norsok_m506_expected_point"]["sources"]
    assert source["year"] == 2026
    assert "/308bef1dfb17a2c01ce6f6a22997e0b656d9dc75/" in source["url"]


def test_neqsim_pin_date_blob_and_values(rows):
    """Review round 6: the pin was read through the GitHub API. Commit 308bef1d
    is dated 18 Nov 2026, and the Java file is blob 6fb6544a. Its Kt table
    and equations give both checked rates."""
    row = rows["cp.norsok_m506_expected_point"]
    source, = row["sources"]
    assert source["commit_date"] == "2026-11-18"
    assert source["blob"] == "6fb6544a1c22f6aaee252643efb4638d5654653a"
    kt = dict(zip((5, 15, 20, 40, 60, 80, 90, 120, 150),
                  map(float, source["value"].split("= ")[1].split("/"))))
    assert kt[20] == 4.762 and kt[60] == 10.695
    # Knot 2 (20 degC, pH 4.6 is not below 4.6): quadratic f(pH); fCO2 1 bar, 19 Pa.
    assert round(kt[20] * (5.1885 + 4.6 * (-1.2353 + 0.0708 * 4.6)), 5) == 4.78223
    # Knot 4 (60 degC, pH 4 < 4.6): fugacityBar at 40 bara, 1 mol%, shear 19 Pa.
    fco2 = 0.01 * 40 * 10 ** (40 * (0.0031 - 1.4 / (60 + 273.15)))
    assert round(kt[60] * fco2 ** 0.62 * (1.836 - 0.1818 * 4), 5) == 6.30919
    values = {c["value"] for c in row["checks"]}
    assert {4.78223, 6.30919} <= values


def test_b314_403_2_1_in_2016_and_2022_contents(rows):
    """Review round 6: the 2016 contents claim rests on ASME's own preview."""
    row = rows["corrosion.b314.ca.treatment"]
    assert row["verdict"] == "assumed"
    assert "2016 and 2022 tables of contents" in row["finding"]
    by_year = {s["year"]: s for s in row["sources"] if s["publisher"] == "ASME"}
    assert set(by_year) == {2016, 2022}
    assert by_year[2016]["url"] == (
        "https://www.asme.org/getmedia/f01b24e0-3f31-4ac0-916b-6ecb2b1d9b64/35826.pdf#page=4")
    assert "PDF p. 4" in by_year[2016]["locator"]
    assert "Table 403.2.1-1" in by_year[2016]["value"]


def test_checklist_refuses_lost_calculation(audit):
    incomplete = deepcopy(audit)
    incomplete["provisions"][0]["checks"].pop()
    with pytest.raises(AssertionError):
        test_every_check_recomputes(incomplete)


def test_hsci_density_includes_the_module_datasheet(rows):
    sources = rows["cp.iccp.hsci_density"]["sources"]
    assert any("04-200-R1" in s["title"] and "7.0 g/cm3" in s["value"] for s in sources)


def test_wj_replacement_dated_to_21st_edition_supplement_3(rows):
    """Review round 4: WJ replaced X and X' by October 2007, not in 2014."""
    assert "22nd edition (2014) replaced" not in AUDIT.read_text(encoding="utf-8")
    for rid in ("fatigue.api2a.x", "fatigue.api2a.x_prime"):
        row = rows[rid]
        assert "Supplement 3 (October 2007)" in row["finding"], rid
        assert "December 2000" in row["finding"], rid
        urls = [s["url"] for s in row["sources"]]
        assert any("f86ed982222e44c3b6ee42dc9ba39833" in u for u in urls), rid
        assert any("677aa.pdf" in u for u in urls), rid


def test_usna_table_7_1_quoted_as_printed(rows):
    """Review round 5: USNA Table 7.1 p. 13 prints graphite 10 A/m2 and 30-450
    g/A-yr, scrap steel 200-9,000 g/A-yr; "10-30" mixed two columns."""
    text = AUDIT.read_text(encoding="utf-8")
    assert "10-30 A/m2" not in text

    def usna(rid):
        src, = [s for s in rows[rid]["sources"] if "USNA" in s["title"]]
        assert src["url"].endswith("#page=13") and "p. 13" in src["locator"], rid
        return src["value"]

    assert usna("cp.iccp.graphite_max_current_density").startswith("10 A/m2 ")
    assert usna("cp.iccp.graphite_consumption").startswith("30-450 g/A-yr")
    assert usna("cp.iccp.scrap_steel").startswith("200-9,000 g/A-yr")
    assert "7.1 % below" in rows["cp.iccp.graphite_max_current_density"]["finding"]
    # Code's 20 lb = 9,071.8 g sits above the printed range, and 02N repeats
    # TP-16 (the cited source), so no two independent sources agree.
    scrap = rows["cp.iccp.scrap_steel"]
    assert scrap["verdict"] == "assumed"
    assert "repeats the TP-16" in scrap["finding"]


def test_register_note_counts_refuses_null_row():
    with pytest.raises(ValueError, match="k: register row must be a mapping"):
        register_note_counts({"k": None})
