"""Consistency of the multi-source provision check, part 4 (naval architecture).

``docs/standards/code-provision-source-check-naval-architecture-stability.yaml``
records a verdict per provision. These tests keep the recorded counts equal to
the rows, recompute every arithmetic ``checks`` entry, and pin the rows whose
evidence is one source, a disagreement or an unread text, so that a later edit
cannot promote them without new evidence.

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
AUDIT = REPO / "docs" / "standards" / "code-provision-source-check-naval-architecture-stability.yaml"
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
    assert audit["meta"]["counts"] == {"provisions": 26, "confirmed": 5, "issue": 10, "assumed": 11}


def test_issue_rows_name_an_issue_and_others_do_not(audit):
    for row in audit["provisions"]:
        if row["verdict"] == "issue":
            assert str(row.get("issue", "")).startswith("#"), row["id"]
        else:
            assert "issue" not in row, row["id"]


def test_confirmed_rows_have_two_opened_sources(audit):
    for row in audit["provisions"]:
        if row["verdict"] == "confirmed":
            opened = [s for s in row["sources"] if s["seen"] == "opened"]
            assert len(opened) >= 2, row["id"]


def test_rows_without_sources_say_what_was_tried(audit):
    for row in audit["provisions"]:
        if not row["sources"]:
            assert row["verdict"] == "assumed", row["id"]
            assert row.get("tried"), row["id"]


def test_files_named_exist(audit):
    for row in audit["provisions"]:
        assert (REPO / row["file"]).is_file(), (row["id"], row["file"])


def test_every_check_recomputes(audit):
    checks = [(r["id"], c) for r in audit["provisions"] for c in r.get("checks", [])]
    assert len(checks) >= 25
    for rid, c in checks:
        got = evaluate(c["expr"])
        assert got == pytest.approx(c["value"], abs=0.5 * 10 ** -_decimals(c["value"])), (rid, c)


@pytest.mark.parametrize(
    "rid",
    [
        "stability.modu2009.damage_example",
        "hull.s11a.partial_factors",
        "tonnage.itc69.net",
        "fuel.lh2_nbp",
        "fuel.nh3_nbp",
        "fuel.nh3_lhv",
        "fuel.methanol_lhv",
        "hydrostatics.unit_conversions",
    ],
)
def test_single_source_rows_stay_assumed(rows, rid):
    assert rows[rid]["verdict"] == "assumed"


@pytest.mark.parametrize(
    "rid, issue",
    [
        ("stability.cfr170.weather", "#6054"),
        ("stability.cfr173.lifting_criteria", "#6177"),
        ("naval.icll.type_b_freeboard", "#6178"),
        ("hydrostatics.g_standard", "#6179"),
        ("hull.s11.wave_bm", "#6180"),
        ("hull.s11.wave_sf", "#6180"),
        ("hull.s11.permissible_stress", "#6180"),
        ("scantlings.dnv.plate_pressure", "#6181"),
        ("scantlings.dnv.min_thickness", "#6181"),
        ("scantlings.dnv.material_factor", "#6181"),
    ],
)
def test_disagreements_point_to_their_issue(rows, rid, issue):
    assert rows[rid]["verdict"] == "issue"
    assert rows[rid]["issue"] == issue


def test_recorded_values_match_the_code():
    """The audit quotes these code values; a change in the code must revisit it."""
    from digitalmodel.alt_fuel_ship_sizing import constants
    from digitalmodel.hydrostatics import fluid_column
    from digitalmodel.naval_architecture import maneuvering_envelope as me
    from digitalmodel.naval_architecture import reference_constants as rc

    assert (rc.IMO_AREA_30_MIN, rc.IMO_AREA_40_MIN, rc.IMO_AREA_30_40_MIN) == (0.055, 0.09, 0.03)
    assert (rc.IMO_GZ_30_MIN, rc.IMO_MAX_GZ_ANGLE_MIN, rc.IMO_GM_MIN) == (0.20, 25.0, 0.15)
    assert (me.IMO_ADVANCE_LIMIT_L, me.IMO_TACTICAL_DIAMETER_LIMIT_L) == (4.5, 5.0)
    assert (me.IMO_INITIAL_TURNING_LIMIT_L, me.IMO_STOPPING_TRACK_REACH_LIMIT_L) == (2.5, 15.0)
    assert fluid_column.G_STANDARD == 9.81
    assert constants.H2_LOWER_HEATING_VALUE_MJ_PER_KG == 119.96
    assert constants.METHANOL_LOWER_HEATING_VALUE_MJ_PER_KG == 19.9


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
        check_counts({**empty, "provisions": np.int64(0)}, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "issue": float("nan")}, [])
    with pytest.raises(ValueError):
        check_counts(empty, [{"id": "a", "verdict": "issue"}])


def test_evaluate_refuses_nan_and_names():
    with pytest.raises(ValueError):
        evaluate("1e400*0")
    with pytest.raises(ValueError):
        evaluate("0.0*1e400")
    with pytest.raises(NameError):
        evaluate("__import__('os')")
    assert evaluate("0*1.0") == 0.0
    assert evaluate("min(0.5*12, 10)") == 6.0
