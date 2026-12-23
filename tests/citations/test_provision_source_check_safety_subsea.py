"""Consistency of the multi-source provision check, part 6 of 6.

``docs/standards/code-provision-source-check-safety-subsea-integrity-lifting.yaml``
records a verdict per provision (safety and seismic, subsea, asset integrity and
RBI, lifting). These tests keep the recorded counts equal to the rows, recompute
every arithmetic ``checks`` entry, require each row's files to exist, refuse
document-sharing hosts as sources, and check that each register the rows cover
points back to the audit file.

Metadata and arithmetic only; no runtime value of the package is asserted.
"""

from __future__ import annotations

import math
from collections import Counter
from pathlib import Path
from urllib.parse import urlparse

import numpy as np
import pytest
import yaml

REPO = Path(__file__).resolve().parents[2]
AUDIT_NAME = "code-provision-source-check-safety-subsea-integrity-lifting.yaml"
AUDIT = REPO / "docs" / "standards" / AUDIT_NAME
VERDICTS = ("confirmed", "issue", "assumed")
KINDS = {
    "standards-body", "regulator", "government", "publisher", "peer-reviewed",
    "university", "operator-open-source", "manufacturer",
}
# Hosts that serve unofficial copies of standards; never a source here.
SHARING_HOSTS = (
    "scribd.com", "pdfcoffee.com", "dokumen.pub", "studocu.com", "vdocuments",
    "idoc.pub", "kupdf", "docplayer", "pdfslide", "documents.pub", "dokumen.tips",
)
REGISTERS = (
    "src/digitalmodel/technical_safety/data/technical_safety_criteria.yml",
    "src/digitalmodel/foam_system/data/fire_water_pump_criteria.yml",
    "src/digitalmodel/asset_integrity/safety_case/data/lopa_criteria.yml",
)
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


def is_sharing_host(url: str) -> bool:
    """True when the URL's host is a document-sharing site."""
    host = (urlparse(url).hostname or "").lower()
    return any(h in host for h in SHARING_HOSTS)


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


def test_assumed_rows_say_what_was_tried_or_why(audit):
    for row in audit["provisions"]:
        if row["verdict"] == "assumed":
            assert row.get("tried") or row.get("finding"), row["id"]


def test_files_exist(audit):
    for row in audit["provisions"]:
        files = row["file"] if isinstance(row["file"], list) else [row["file"]]
        for name in files:
            assert (REPO / name).is_file(), (row["id"], name)


def test_sources_are_public_and_well_formed(audit):
    for row in audit["provisions"]:
        for src in row["sources"]:
            assert src["url"].startswith("https://"), (row["id"], src["url"])
            assert not is_sharing_host(src["url"]), (row["id"], src["url"])
            assert src["kind"] in KINDS, (row["id"], src["kind"])
            for key in ("title", "publisher", "locator", "value"):
                assert str(src.get(key, "")).strip(), (row["id"], key)


def test_every_check_recomputes(audit):
    checks = [(r["id"], c) for r in audit["provisions"] for c in r.get("checks", [])]
    assert checks
    for rid, c in checks:
        got = evaluate(c["expr"])
        assert got == pytest.approx(c["value"], abs=0.5 * 10 ** -_decimals(c["value"])), (rid, c)


@pytest.mark.parametrize("register", REGISTERS)
def test_registers_point_to_the_audit(register):
    text = (REPO / register).read_text(encoding="utf-8")
    assert AUDIT_NAME in text, register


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


def test_tally_empty_and_numpy_int_counts():
    empty = {"provisions": 0, "confirmed": 0, "issue": 0, "assumed": 0}
    assert tally([]) == empty
    check_counts(empty, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "provisions": np.int32(0)}, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "confirmed": np.int64(0)}, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "issue": float("nan")}, [])
    with pytest.raises(ValueError):
        check_counts(empty, [{"id": "a", "verdict": "issue"}])


def test_evaluate_refuses_nan_inf_and_names():
    with pytest.raises(ValueError):
        evaluate("1e400*0")
    with pytest.raises(ValueError):
        evaluate("1e400")
    with pytest.raises(NameError):
        evaluate("__import__('os')")
    assert evaluate("0") == 0.0
    assert evaluate("min(0.5*12, 10)") == 6.0


def test_sharing_host_check():
    assert is_sharing_host("https://www.scribd.com/document/1")
    assert is_sharing_host("https://pdfcoffee.com/x.pdf")
    assert not is_sharing_host("https://rules.dnv.com/docs/pdf/x.pdf")
    assert not is_sharing_host("not a url")
