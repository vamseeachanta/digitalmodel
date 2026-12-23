"""Consistency of the multi-source provision check, part 3 (geotechnical and drilling).

``docs/standards/code-provision-source-check-geotechnical-drilling.yaml``
records a verdict per provision. These tests keep the recorded counts equal to
the rows, recompute every arithmetic ``checks`` entry, require two sources for
a confirmed row and an issue for a disagreement, and keep sharing-site copies
out of the sources.

Metadata and arithmetic only; no runtime value of the package is asserted.
"""

from __future__ import annotations

import copy
import math
from collections import Counter
from decimal import ROUND_HALF_UP, Decimal, InvalidOperation
from pathlib import Path

import numpy as np
import pytest
import yaml

REPO = Path(__file__).resolve().parents[2]
AUDIT = REPO / "docs" / "standards" / "code-provision-source-check-geotechnical-drilling.yaml"
EVIDENCE = REPO / "src" / "digitalmodel" / "citations" / "edition_evidence.yaml"
VERDICTS = ("confirmed", "issue", "assumed")
WEAK_KINDS = {"catalogue", "software-vendor", "practitioner"}
SHARING_SITES = ("scribd.", "slideshare.", "studocu.", "pdfcoffee.", "dokumen.")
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


def rounds_to_stated(got: float, stated) -> bool:
    """True when ``got`` rounds (half up) to ``stated`` at the decimals ``stated`` shows.

    ``stated`` must be the YAML string as written, so that trailing zeros keep
    their precision ("11.970" checks to 0.0005, not 0.005). A number, a NumPy
    scalar, a bool or a non-finite text is refused.
    """
    if not isinstance(stated, str):
        raise TypeError(f"stated value must be the quoted text, got {type(stated).__name__}: {stated!r}")
    try:
        target = Decimal(stated.strip())
    except InvalidOperation as exc:
        raise ValueError(f"not a number: {stated!r}") from exc
    if not target.is_finite():
        raise ValueError(f"non-finite stated value: {stated!r}")
    got = float(got)
    if not math.isfinite(got):
        raise ValueError(f"non-finite computed value: {got!r}")
    return Decimal(repr(got)).quantize(target, rounding=ROUND_HALF_UP) == target


def check_problems(row) -> list[str]:
    """Checks in ``row`` whose expression does not round to the stated value."""
    problems = []
    for c in row.get("checks", []):
        if not rounds_to_stated(evaluate(c["expr"]), c["value"]):
            problems.append(f"{row['id']}: {c['expr']} = {evaluate(c['expr'])!r}, stated {c['value']!r}")
    return problems


def confirmed_source_problems(row) -> list[str]:
    """Why a confirmed row's sources do not make two independent public sources."""
    rid = row.get("id")
    sources = row.get("sources")
    if not isinstance(sources, list):
        return [f"{rid}: no sources list"]
    problems = []
    for s in sources:
        if not isinstance(s, dict) or not s.get("url") or not s.get("publisher"):
            problems.append(f"{rid}: source without url or publisher: {s!r}")
    if problems:
        return problems
    urls = [s["url"] for s in sources]
    if len(set(urls)) != len(urls):
        problems.append(f"{rid}: duplicate citation")
    if len({s["publisher"] for s in sources}) < 2:
        problems.append(f"{rid}: fewer than two publishers")
    if not any(s.get("kind") not in WEAK_KINDS for s in sources):
        problems.append(f"{rid}: every source is weak")
    if not any(s.get("seen") == "opened" for s in sources):
        problems.append(f"{rid}: no source opened")
    by_url = {s["url"]: s for s in sources}
    for entry in row.get("value_sources", []):
        cited = entry.get("urls") or []
        missing = [u for u in cited if u not in by_url]
        if missing:
            problems.append(f"{rid} {entry.get('value')}: urls not in sources: {missing}")
            continue
        if len(set(cited)) < 2 or len({by_url[u]["publisher"] for u in cited}) < 2:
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
    twice = [{"url": nan, "publisher": "p", "kind": "regulator", "seen": "opened"}] * 2
    assert "a: duplicate citation" in confirmed_source_problems({"id": "a", "sources": twice})
    ok = [{"url": "u", "publisher": "p", "kind": "regulator", "seen": "opened"},
          {"url": "v", "publisher": "q", "kind": "practitioner", "seen": "search"}]
    assert confirmed_source_problems({"id": "a", "sources": ok}) == []
    assert confirmed_source_problems({"id": "a", "sources": ok,
                                      "value_sources": [{"value": "1", "urls": ["u", "w"]}]})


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
