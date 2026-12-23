"""Consistency of the multi-source provision check, part 3 (geotechnical and drilling).

``docs/standards/code-provision-source-check-geotechnical-drilling.yaml``
records a verdict per provision. These tests keep the recorded counts equal to
the rows, recompute every arithmetic ``checks`` entry, require two sources for
a confirmed row and an issue for a disagreement, and keep sharing-site copies
out of the sources.

Metadata and arithmetic only; no runtime value of the package is asserted.
"""

from __future__ import annotations

import math
from collections import Counter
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


def _decimals(value) -> int:
    text = repr(float(value))
    return 0 if "e" in text else max(len(text.split(".")[1]), 1)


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
    for row in audit["provisions"]:
        if row["verdict"] == "confirmed":
            sources = row["sources"]
            assert len(sources) >= 2, row["id"]
            assert any(s["kind"] not in WEAK_KINDS for s in sources), row["id"]
            assert any(s.get("seen") == "opened" for s in sources), row["id"]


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
    checks = [(r["id"], c) for r in audit["provisions"] for c in r.get("checks", [])]
    assert len(checks) >= 25
    for rid, c in checks:
        got = evaluate(c["expr"])
        assert got == pytest.approx(c["value"], rel=0, abs=0.5 * 10 ** -_decimals(c["value"])), (rid, c)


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
