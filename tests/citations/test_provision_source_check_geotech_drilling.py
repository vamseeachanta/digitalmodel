"""Consistency of the multi-source provision check, part 3 (geotechnical and drilling).

``docs/standards/code-provision-source-check-geotechnical-drilling.yaml``
records a verdict per provision. These tests keep the recorded counts equal to
the rows, recompute every arithmetic ``checks`` entry, require two sources for
a confirmed row and an issue for a disagreement, and keep sharing-site copies
out of the sources.

Metadata and arithmetic only; no runtime value of the package is asserted. Rows
with ``resolved`` are checked against the current source and register text.
"""

from __future__ import annotations

import ast
import copy
import math
import operator
from collections import Counter
from decimal import Decimal, InvalidOperation
from fractions import Fraction
from pathlib import Path

import numpy as np
import pytest
import yaml

REPO = Path(__file__).resolve().parents[2]
AUDIT = REPO / "docs" / "standards" / "code-provision-source-check-geotechnical-drilling.yaml"
EVIDENCE = REPO / "src" / "digitalmodel" / "citations" / "edition_evidence.yaml"
VERDICTS = ("confirmed", "issue", "assumed")
WEAK_KINDS = {"catalogue", "software-vendor", "practitioner"}
STRONG_KINDS = {"standards-body", "regulator", "government", "industry-body", "peer-reviewed",
                "university", "publisher"}
SHARING_SITES = ("scribd.", "slideshare.", "studocu.", "pdfcoffee.", "dokumen.")
_NAMES = {"sqrt": math.sqrt, "log": math.log, "log10": math.log10, "min": min, "max": max}
_BINARY = {ast.Add: operator.add, ast.Sub: operator.sub, ast.Mult: operator.mul,
           ast.Div: operator.truediv, ast.Pow: operator.pow}
_UNARY = {ast.USub: operator.neg, ast.UAdd: operator.pos}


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


def _exact_literal(text: str):
    """A numeric literal as the exact decimal it is written as."""
    if not math.isfinite(float(text)):
        raise ValueError(f"literal out of range: {text!r}")
    return Fraction(text.replace("_", ""))


def _eval_node(node, expr: str):
    if isinstance(node, ast.Expression):
        return _eval_node(node.body, expr)
    if isinstance(node, ast.Constant):
        if isinstance(node.value, bool) or not isinstance(node.value, (int, float)):
            raise ValueError(f"not a number literal in {expr!r}: {node.value!r}")
        return _exact_literal(ast.get_source_segment(expr, node))
    if isinstance(node, ast.UnaryOp) and type(node.op) in _UNARY:
        return _UNARY[type(node.op)](_eval_node(node.operand, expr))
    if isinstance(node, ast.BinOp) and type(node.op) in _BINARY:
        return _BINARY[type(node.op)](_eval_node(node.left, expr), _eval_node(node.right, expr))
    if isinstance(node, ast.Call) and isinstance(node.func, ast.Name) and not node.keywords:
        if node.func.id not in _NAMES:
            raise NameError(f"name {node.func.id!r} is not allowed in {expr!r}")
        return _NAMES[node.func.id](*(_eval_node(a, expr) for a in node.args))
    if isinstance(node, ast.Name):
        raise NameError(f"name {node.id!r} is not allowed in {expr!r}")
    raise ValueError(f"unsupported syntax in {expr!r}: {type(node).__name__}")


def evaluate(expr: str):
    """Evaluate a check expression; +, -, *, / and integer powers stay exact.

    Literals are read as the decimals they are written as, so ``0.5*(1-0.33)``
    is exactly 0.335 (a Fraction), not the float 0.33499999999999996. A
    fractional power, sqrt or log falls back to float, and a non-finite result
    is refused.
    """
    value = _eval_node(ast.parse(expr, mode="eval"), expr)
    try:
        finite = math.isfinite(float(value))
    except OverflowError:
        finite = False
    if not finite:
        raise ValueError(f"non-finite result for {expr!r}")
    return value


def _as_fraction(got) -> Fraction:
    """The exact value of a computed result; a float is taken as its shortest repr."""
    if isinstance(got, Fraction):
        return got
    if isinstance(got, (int, np.integer)) and not isinstance(got, (bool, np.bool_)):
        return Fraction(int(got))
    got = float(got)
    if not math.isfinite(got):
        raise ValueError(f"non-finite computed value: {got!r}")
    return Fraction(Decimal(repr(got)))


def rounds_to_stated(got, stated) -> bool:
    """True when ``got`` rounds (half up) to ``stated`` at the decimals ``stated`` shows.

    ``stated`` must be the YAML string as written, so that trailing zeros keep
    their precision ("11.970" checks to 0.0005, not 0.005). A number, a NumPy
    scalar, a bool or a non-finite text is refused. ``got`` may be a Fraction
    from ``evaluate`` (exact), an int or NumPy integer, or a float. Ties round
    away from zero, decided on the exact value.
    """
    if not isinstance(stated, str):
        raise TypeError(f"stated value must be the quoted text, got {type(stated).__name__}: {stated!r}")
    try:
        target = Decimal(stated.strip())
    except InvalidOperation as exc:
        raise ValueError(f"not a number: {stated!r}") from exc
    if not target.is_finite():
        raise ValueError(f"non-finite stated value: {stated!r}")
    exact = _as_fraction(got)
    scale = Fraction(10) ** -target.as_tuple().exponent
    units = math.floor(abs(exact) * scale + Fraction(1, 2))
    rounded = Fraction(units if exact >= 0 else -units) / scale
    return rounded == Fraction(target)


def check_problems(row) -> list[str]:
    """Checks in ``row`` whose expression does not round to the stated value."""
    problems = []
    for c in row.get("checks", []):
        if not rounds_to_stated(evaluate(c["expr"]), c["value"]):
            problems.append(f"{row['id']}: {c['expr']} = {evaluate(c['expr'])!r}, stated {c['value']!r}")
    return problems


def _pub(source) -> str:
    """Publisher key: blanks and case do not make a second publisher."""
    return " ".join(source["publisher"].split()).casefold()


def _url(value: str) -> str:
    """URL key: surrounding blanks and a trailing slash do not make a second citation."""
    return value.strip().rstrip("/")


def _text(value) -> bool:
    """True for a str with something other than blanks (refuses NaN, None, numbers)."""
    return isinstance(value, str) and bool(value.strip())


def confirmed_source_problems(row) -> list[str]:
    """Why a confirmed row's sources do not make two independent public sources."""
    rid = row.get("id")
    sources = row.get("sources")
    if not isinstance(sources, list):
        return [f"{rid}: no sources list"]
    problems = []
    for s in sources:
        if not isinstance(s, dict):
            problems.append(f"{rid}: source is not a mapping: {s!r}")
            continue
        for field in ("url", "publisher"):
            if not _text(s.get(field)):
                problems.append(f"{rid}: source {field} is not nonblank text: {s.get(field)!r}")
        kind = s.get("kind")
        if kind not in STRONG_KINDS | WEAK_KINDS:
            problems.append(f"{rid}: unknown source kind {kind!r} for {s.get('url')!r}")
    if problems:
        return problems
    urls = [_url(s["url"]) for s in sources]
    if len(set(urls)) != len(urls):
        problems.append(f"{rid}: duplicate citation")
    if len({_pub(s) for s in sources}) < 2:
        problems.append(f"{rid}: fewer than two publishers")
    if not any(s["kind"] in STRONG_KINDS for s in sources):
        problems.append(f"{rid}: every source is weak")
    if not any(s.get("seen") == "opened" for s in sources):
        problems.append(f"{rid}: no source opened")
    by_url = {_url(s["url"]): s for s in sources}
    for entry in row.get("value_sources", []):
        cited = [_url(u) for u in entry.get("urls") or []]
        missing = [u for u in cited if u not in by_url]
        if missing:
            problems.append(f"{rid} {entry.get('value')}: urls not in sources: {missing}")
            continue
        unsupported = [u for u in cited if entry.get("value") not in (by_url[u].get("supports") or [])]
        if unsupported:
            problems.append(f"{rid} {entry.get('value')}: source does not support this value: {unsupported}")
        if len(set(cited)) < 2 or len({_pub(by_url[u]) for u in cited}) < 2:
            problems.append(f"{rid} {entry.get('value')}: needs two publishers")
    return problems


@pytest.fixture(scope="module")
def audit():
    return yaml.safe_load(AUDIT.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def rows(audit):
    return {r["id"]: r for r in audit["provisions"]}


def test_ids_unique(audit):
    ids = [r["id"] for r in audit["provisions"]]
    assert len(ids) == len(set(ids))


def test_meta_counts_match_rows(audit):
    check_counts(audit["meta"]["counts"], audit["provisions"])


def test_issue_rows_name_a_listed_issue_and_others_do_not(audit):
    listed = set(audit["meta"]["issues"])
    used = set()
    for row in audit["provisions"]:
        if row["verdict"] == "issue":
            assert row.get("issue") in listed, row["id"]
            used.add(row["issue"])
        else:
            assert "issue" not in row, row["id"]
    assert used == listed


def test_confirmed_rows_have_two_sources_one_not_weak(audit):
    problems = [p for r in audit["provisions"] if r["verdict"] == "confirmed"
                for p in confirmed_source_problems(r)]
    assert problems == []


def test_unit_constants_name_two_publishers_per_value(rows):
    row = rows["well.kick.unit_constants"]
    assert [e["value"] for e in row["value_sources"]] == ["0.052", "1029.4"]
    assert confirmed_source_problems(row) == []


def test_assumed_rows_say_what_was_tried(audit):
    for row in audit["provisions"]:
        if row["verdict"] == "assumed":
            assert str(row.get("tried", "")).strip(), row["id"]


def test_no_sharing_site_sources(audit):
    for row in audit["provisions"]:
        for source in row["sources"]:
            url = str(source.get("url", "")).lower()
            assert not any(site in url for site in SHARING_SITES), (row["id"], url)


def test_row_files_exist(audit):
    for row in audit["provisions"]:
        assert (REPO / row["file"]).exists(), (row["id"], row["file"])


def test_every_check_recomputes(audit):
    checks = [c for r in audit["provisions"] for c in r.get("checks", [])]
    assert len(checks) >= 25
    assert all(isinstance(c["value"], str) for c in checks)
    assert [p for r in audit["provisions"] for p in check_problems(r)] == []


def test_api5c3_edition_row_is_internal_not_issue(rows):
    row = rows["well.tubulars.api5c3_edition"]
    assert row["verdict"] == "assumed"
    assert "#6184" in row["finding"]


def test_rows_fixed_by_6471_say_resolved_and_match_the_code(rows):
    # #6471 (fix for #6184) relabelled design_envelope.py and the register after
    # the 23 Dec observation; the verdicts stay dated, the rows say what the code
    # says now, and the code text still says it.
    for rid in ("well.tubulars.iso10400_label", "well.tubulars.api5c3_edition"):
        resolved = rows[rid].get("resolved")
        assert isinstance(resolved, str) and "#6471" in resolved, rid
    assert "ISO/TR 10400:2007" in rows["well.tubulars.iso10400_label"]["resolved"]
    envelope = (REPO / "src" / "digitalmodel" / "well" / "tubulars" / "design_envelope.py").read_text(
        encoding="utf-8")
    assert 'CODE_REFERENCE = "API TR 5C3 / ISO/TR 10400:2007"' in envelope
    assert "ISO 10400:2011" not in envelope

    row = rows["well.tubulars.api5c3_edition"]
    assert "Bulletin 5C3 1994" in row["finding"]
    assert "keeps the reconciliation" not in row["finding"]
    register = (REPO / "docs" / "domains" / "codes-register.md").read_text(encoding="utf-8")
    line = next(l for l in register.splitlines() if l.startswith("| API Bulletin 5C3 |"))
    assert "6th edition (1994)" in line and "well/tubulars/casing.py" in line
    tr_line = next(l for l in register.splitlines() if l.startswith("| API 5C3 / API TR 5C3 |"))
    assert "casing.py" not in tr_line


def test_mudmat_row_does_not_call_merged_pr_open(rows):
    finding = rows["geotech.mudmat.brinch_hansen"]["finding"]
    assert "Open PRs #6073" not in finding
    assert "#6073" in finding and "arctan(D/B)" in finding


# -- regressions: mutations that passed before -------------------------------------


def test_duplicate_citation_fails_confirmed_row(rows):
    row = copy.deepcopy(rows["well.kick.unit_constants"])
    row["sources"] = [row["sources"][0], row["sources"][0]]
    assert confirmed_source_problems(row)


def test_one_publisher_twice_fails_confirmed_row(rows):
    row = copy.deepcopy(rows["well.kick.unit_constants"])
    second = dict(row["sources"][0], url="https://example.org/other-iadc-page")
    row["sources"] = [row["sources"][0], second]
    row.pop("value_sources")
    assert any("publishers" in p for p in confirmed_source_problems(row))


def test_value_with_one_publisher_fails_confirmed_row(rows):
    row = copy.deepcopy(rows["well.kick.unit_constants"])
    row["value_sources"][0]["urls"] = [row["value_sources"][0]["urls"][0]] * 2
    assert any("0.052" in p for p in confirmed_source_problems(row))


def test_trailing_zero_precision_catches_11_974(rows):
    row = copy.deepcopy(rows["geotech.piles.sand_table"])
    target = next(c for c in row["checks"] if c["value"] == "11.970")
    target["expr"] = "250*47.896/1000"
    assert check_problems(row)
    assert check_problems(rows["geotech.piles.sand_table"]) == []


def test_kick_tolerance_example_reports_no_tolerance(rows):
    checks = {c["what"]: evaluate(c["expr"]) for c in rows["well.kick.method"]["checks"]}
    assert checks["#3842 influx height at KI 0.5 ppg, ft (no tolerance)"] < 0


def test_single_source_riser_rows_stay_assumed(rows):
    for rid in ("riser.16q.fwt_fbt", "riser.16q.slip_ring_equation", "riser.16q.tensioner_factor",
                "riser.16q.flexjoint_angles", "riser.16q.von_mises_factor", "riser.16q.stress_range"):
        assert rows[rid]["verdict"] == "assumed", rid


def test_pile_soil_evidence_record_points_to_audit():
    records = {r["id"]: r for r in yaml.safe_load(EVIDENCE.read_text(encoding="utf-8"))["records"]}
    record = records["api-rp-2a-wsd-2000-pile-soil"]
    assert "docs/standards/code-provision-source-check-geotechnical-drilling.yaml" in record["evidence"]
    assert "#6183" in record["evidence"]
    assert record["not_checked"] == []


# -- unusual inputs to the helpers ------------------------------------------------


def test_tally_refuses_missing_verdict_and_missing_id():
    with pytest.raises(ValueError):
        tally([{"id": "a"}])
    with pytest.raises(ValueError):
        tally([{"verdict": "assumed"}])
    with pytest.raises(ValueError):
        tally([{"id": "a", "verdict": float("nan")}])
    with pytest.raises(ValueError):
        tally([None])


def test_tally_empty_zero_and_numpy_int_counts():
    empty = {"provisions": 0, "confirmed": 0, "issue": 0, "assumed": 0}
    assert tally([]) == empty
    check_counts(empty, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "provisions": np.int64(0)}, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "assumed": float("nan")}, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "confirmed": True}, [])
    with pytest.raises(ValueError):
        check_counts(empty, [{"id": "a", "verdict": "confirmed"}])


def test_rounds_to_stated_keeps_trailing_zeros_and_refuses_odd_inputs():
    assert rounds_to_stated(11.97006, "11.970")
    assert not rounds_to_stated(11.974, "11.970")
    assert rounds_to_stated(11.974, "11.97")
    assert rounds_to_stated(-118.5185, "-118.5")
    assert rounds_to_stated(1.0, "1.0")
    for bad in (11.97, np.int32(12), np.float64(11.97), True, None):
        with pytest.raises(TypeError):
            rounds_to_stated(11.97, bad)
    for bad in ("nan", "inf", "", "11.97 kPa"):
        with pytest.raises(ValueError):
            rounds_to_stated(11.97, bad)
    with pytest.raises(ValueError):
        rounds_to_stated(float("nan"), "11.970")
    assert rounds_to_stated(np.int32(12), "12")


def test_confirmed_source_problems_unusual_rows():
    assert confirmed_source_problems({"id": "a"})  # sources column missing
    assert confirmed_source_problems({"id": "a", "sources": None})
    assert confirmed_source_problems({"id": "a", "sources": [{"url": "u"}, {"url": "v"}]})  # no publisher
    nan = float("nan")
    twice = [{"url": "u", "publisher": "p", "kind": "regulator", "seen": "opened"}] * 2
    assert "a: duplicate citation" in confirmed_source_problems({"id": "a", "sources": twice})
    nan_url = [{"url": nan, "publisher": "p", "kind": "regulator", "seen": "opened"},
               {"url": "v", "publisher": "q", "kind": "regulator", "seen": "opened"}]
    assert any("url" in p for p in confirmed_source_problems({"id": "a", "sources": nan_url}))
    ok = [{"url": "u", "publisher": "p", "kind": "regulator", "seen": "opened", "supports": ["1"]},
          {"url": "v", "publisher": "q", "kind": "practitioner", "seen": "search", "supports": ["1"]}]
    assert confirmed_source_problems({"id": "a", "sources": ok}) == []
    assert confirmed_source_problems({"id": "a", "sources": ok,
                                      "value_sources": [{"value": "1", "urls": ["u", "v"]}]}) == []
    assert confirmed_source_problems({"id": "a", "sources": ok,
                                      "value_sources": [{"value": "1", "urls": ["u", "w"]}]})
    assert confirmed_source_problems({"id": "a", "sources": ok,
                                      "value_sources": [{"value": "2", "urls": ["u", "v"]}]})
    weak_only = [dict(ok[1]), dict(ok[1], url="w", publisher="r")]
    assert any("weak" in p for p in confirmed_source_problems({"id": "a", "sources": weak_only}))


def test_evaluate_refuses_nan_inf_and_names():
    with pytest.raises(ValueError):
        evaluate("1e400*0")
    with pytest.raises(ValueError):
        evaluate("1e400")
    with pytest.raises(ZeroDivisionError):
        evaluate("1/0")
    with pytest.raises(NameError):
        evaluate("__import__('os')")
    assert evaluate("max(0, 3 - 0.8*5)") == 0.0


# -- round 3 regressions: mutations the round 2 tests still passed ------------------


def test_iadc_items_match_the_formula_sheet(rows, audit):
    """IADC Rev. 4 p. 2: items 10-11 divide by 1029.4, items 13-14 multiply by 0.052."""
    finding = rows["well.kick.unit_constants"]["finding"]
    assert "0.052: IADC items 13 and 14" in finding
    assert "1029.4: IADC items 10 and 11" in finding
    iadc = next(s for s in rows["well.kick.unit_constants"]["sources"] if s["publisher"] == "IADC")
    assert iadc["locator"].startswith("p. 2 items 10, 11 (1029.4), 13, 14 (0.052)")


def test_d010_2013_row_cites_an_edition_4_source(rows):
    row = rows["well.barriers.norsok_d010_rev4"]
    urls = [s["url"] for s in row["sources"]]
    assert any("aktivitetsforskriften_veiledning" in u for u in urls)
    assert any("regelverksendringer-2021" in s["url"] for s in rows["well.kick.norsok_d010_rev5"]["sources"])
    assert confirmed_source_problems(row) == []


def test_one_regulator_under_two_names_is_one_publisher(rows):
    # Round 3 note: without Standard Norge the D-010 2013 row has only the
    # regulator (Petroleumstilsynet, since renamed Havindustritilsynet).
    row = copy.deepcopy(rows["well.barriers.norsok_d010_rev4"])
    row["sources"] = [s for s in row["sources"] if s["publisher"] != "Standard Norge"]
    assert len(row["sources"]) == 2
    assert any("publishers" in p for p in confirmed_source_problems(row))


@pytest.mark.parametrize("pub_b, url_b", [("p ", "u2"), ("P", "u2"), ("q", "u/"), ("q", " u ")])
def test_publisher_and_url_compare_after_normalising(pub_b, url_b):
    row = {"id": "x", "sources": [
        {"url": "u", "publisher": "p", "kind": "publisher", "seen": "opened"},
        {"url": url_b, "publisher": pub_b, "kind": "publisher", "seen": "opened"}]}
    assert confirmed_source_problems(row)


def test_swapped_value_url_fails_confirmed_row(rows):
    """The 1029.4 page has no 0.052; citing it for 0.052 must fail."""
    row = copy.deepcopy(rows["well.kick.unit_constants"])
    row["value_sources"][0]["urls"][1] = row["value_sources"][1]["urls"][1]
    assert any("0.052" in p and "does not support" in p for p in confirmed_source_problems(row))


def test_missing_kind_is_not_strong(rows):
    row = copy.deepcopy(rows["well.kick.unit_constants"])
    for s in row["sources"]:
        if s["publisher"] == "IADC":
            s.pop("kind")
    assert any("kind" in p for p in confirmed_source_problems(row))


def test_unknown_kind_is_refused(rows):
    row = copy.deepcopy(rows["well.kick.api_rp96"])
    row["sources"][0]["kind"] = "standards body"  # typo of a strong kind
    assert any("kind" in p for p in confirmed_source_problems(row))


@pytest.mark.parametrize("bad", [float("nan"), "", "   ", None, np.int32(1), 0])
def test_blank_or_non_text_publisher_and_url_fail(rows, bad):
    for field in ("publisher", "url"):
        row = copy.deepcopy(rows["well.kick.api_rp96"])
        row["sources"][1][field] = bad
        assert any(field in p for p in confirmed_source_problems(row)), (field, bad)


def test_yaml_nan_publisher_fails(rows):
    row = copy.deepcopy(rows["well.kick.api_rp96"])
    row["sources"][1]["publisher"] = yaml.safe_load("x: .nan")["x"]
    assert confirmed_source_problems(row)


def test_half_up_boundary_uses_exact_decimals():
    """0.5*(1-0.33) is exactly 0.335, which rounds half up to 0.34, not 0.33."""
    assert evaluate("0.5*(1-0.33)") == Fraction(335, 1000)
    assert rounds_to_stated(evaluate("0.5*(1-0.33)"), "0.34")
    assert not rounds_to_stated(evaluate("0.5*(1-0.33)"), "0.33")
    assert rounds_to_stated(evaluate("-0.5*(1-0.33)"), "-0.34")  # half away from zero
    assert rounds_to_stated(evaluate("1.005*1"), "1.01")  # float 1.005 is 1.00499...
    assert evaluate("2**-2") == Fraction(1, 4)
    row = {"id": "a", "checks": [{"expr": "0.5*(1-0.33)", "value": "0.33"}]}
    assert check_problems(row)


def test_boundary_mutation_fails_api_clay_table(rows):
    row = copy.deepcopy(rows["geotech.py_curves.api_clay_table"])
    target = next(c for c in row["checks"] if c["value"] == "0.33")
    target["expr"] = "0.5*(1-0.33)"
    assert check_problems(row)


def test_evaluate_inexact_functions_and_odd_literals():
    assert abs(evaluate("0.5*0.3**(1/3)") - 0.33472) < 1e-5  # fractional power falls back to float
    assert abs(evaluate("sqrt(2)") - math.sqrt(2)) < 1e-15
    assert evaluate("min(1, 0.5*(1-0.33))") == Fraction(335, 1000)
    for bad in ("1j", "'0.33'", "(1).real", "[1][0]", "1 if 1 else 0"):
        with pytest.raises(ValueError):
            evaluate(bad)
    with pytest.raises(NameError):
        evaluate("nan")
    with pytest.raises(ValueError):
        evaluate("10**400")  # exact, but beyond a float
