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


def recompute(check) -> tuple[float, float]:
    """Return (computed, recorded) for one ``checks`` entry; refuse a missing or non-finite value."""
    if not isinstance(check, dict) or "expr" not in check or "value" not in check:
        raise KeyError(f"check needs expr and value: {check!r}")
    recorded = check["value"]
    if isinstance(recorded, bool) or not isinstance(recorded, (int, float)):
        raise TypeError(f"recorded value must be a plain number: {recorded!r}")
    if not math.isfinite(recorded):
        raise ValueError(f"non-finite recorded value: {recorded!r}")
    return evaluate(check["expr"]), float(recorded)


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
    assert audit["meta"]["counts"] == {"provisions": 26, "confirmed": 6, "issue": 11, "assumed": 9}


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
        got, recorded = recompute(c)
        assert got == pytest.approx(recorded, abs=0.5 * 10 ** -_decimals(recorded)), (rid, c)


@pytest.mark.parametrize(
    "rid",
    [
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
        ("stability.modu2009.damage_example", "#6255"),
        ("hull.s11a.partial_factors", "#6254"),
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


def test_cfr170_weather_row_confirmed_after_6054_fix(rows):
    """#6054 is fixed: T is the half-freeboard angle, so the row is confirmed."""
    import inspect

    from digitalmodel.naval_architecture.vessel_stability_screening import (
        weather_criterion_cfr_170_170,
    )

    row = rows["stability.cfr170.weather"]
    assert row["verdict"] == "confirmed" and "issue" not in row
    assert "half_freeboard_immersion_deg" in inspect.signature(
        weather_criterion_cfr_170_170
    ).parameters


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
    assert fluid_column.G_STANDARD == 9.80665
    assert constants.H2_LOWER_HEATING_VALUE_MJ_PER_KG == 119.96
    assert constants.METHANOL_LOWER_HEATING_VALUE_MJ_PER_KG == 19.9


# -- second-reader points, round 1 -----------------------------------------------


def _check_values(row) -> dict[str, float]:
    return {c["expr"]: c["value"] for c in row.get("checks", [])}


def test_s11a_resistance_factor_finding_matches_the_code(rows):
    """Point 1: gamma_R 1.1 passes a hogging case that 1.05 x 1.15 fails.

    Since #6254 the default is the rule's 1.05 x 1.15; the finding's 1.1 is
    supplied explicitly to reproduce the recorded check.
    """
    from digitalmodel.naval_architecture.hull_girder_strength import ultimate_strength_check

    row = rows["hull.s11a.partial_factors"]
    assert row["verdict"] == "issue"
    assert any(s["seen"] == "opened" and "s11a" in s["url"] for s in row["sources"])
    code = ultimate_strength_check(250000, 500000, 1000000, gamma_r=1.1)
    rule = ultimate_strength_check(250000, 500000, 1000000)
    assert rule.gamma_r == pytest.approx(1.05 * 1.15, rel=1e-12)
    assert code.passes and not rule.passes
    values = _check_values(row)
    assert code.design_moment_kn_m == pytest.approx(values["1.0*250000 + 1.2*500000"])
    assert code.factored_capacity_kn_m == pytest.approx(values["1000000/1.1"], abs=0.5)
    assert rule.factored_capacity_kn_m == pytest.approx(values["1000000/(1.05*1.15)"], abs=0.5)


def test_modu_example_points_to_section_3_4(rows):
    """Point 2: 3.6 is watertight integrity; 3.4.1.2 needs 22 deg at 10 deg inclination."""
    row = rows["stability.modu2009.damage_example"]
    assert "3.4.1.2" in row["finding"] and "watertight integrity" in row["finding"]
    assert _check_values(row)["max(10, 7 + 1.5*10)"] == 22.0
    assert all(s["seen"] != "opened" for s in row["sources"])  # 403 to this pass


def test_bottom_plating_is_compared_bottom_to_bottom(rows):
    """Point 3: C304 bottom 5.0 + 0.04, C202 keel 7.0 + 0.05, C402 inner bottom t0 + 0.03.

    The pre-fix bottom value was 10.25 % below C304 (form only); since #6181
    the code gives the rule values.
    """
    from digitalmodel.naval_architecture.scantlings import minimum_plate_thickness

    row = rows["scantlings.dnv.min_thickness"]
    values = _check_values(row)
    rule_bottom = values["5.0 + 0.04*200/sqrt(1.39)"]
    rule_keel = values["7.0 + 0.05*200/sqrt(1.39)"]
    rule_inner = values["7.0 + 0.03*200/sqrt(1.39)"]
    old_bottom = (5.0 + 0.04 * 200) * math.sqrt(235 / 355)
    assert old_bottom == pytest.approx(values["(5.0 + 0.04*200)*sqrt(235/355)"], abs=5e-4)
    exact_rule = 5.0 + 0.04 * 200 / math.sqrt(1.39)
    assert 100 * (1 - old_bottom / exact_rule) == pytest.approx(10.25, abs=0.005)
    assert "10.25 %" in row["finding"] and "31.68" not in row["finding"]
    assert "C202" in row["finding"] and "0.03" in row["finding"]
    bottom = minimum_plate_thickness(200, "bottom", 355)
    keel = minimum_plate_thickness(np.int32(200), "keel", np.int32(355))
    inner = minimum_plate_thickness(200, "inner_bottom", 355)
    assert bottom == pytest.approx(rule_bottom, abs=5e-4)
    assert keel == pytest.approx(rule_keel, abs=5e-4)
    assert inner == pytest.approx(rule_inner, abs=5e-4)
    assert "Fixed under #6181" in row["finding"]


def test_material_factor_between_grades_is_the_grade_met(rows):
    """Second read, round 3: f1 is the grade met (B201), not interpolated."""
    from digitalmodel.naval_architecture.scantlings import (
        material_factor_f1, minimum_plate_thickness)

    row = rows["scantlings.dnv.material_factor"]
    values = _check_values(row)
    finding = " ".join(row["finding"].split())
    assert "linear between grades" not in finding
    assert "highest tabulated yield not above ReH" in finding
    assert material_factor_f1(314) == 1.08 and material_factor_f1(325) == 1.28
    assert minimum_plate_thickness(200, "bottom", 314) == pytest.approx(
        values["5.0 + 0.04*200/sqrt(1.08)"], abs=5e-4)
    assert minimum_plate_thickness(200, "bottom", 345) == pytest.approx(
        values["5.0 + 0.04*200/sqrt(1.35)"], abs=5e-4)


def test_lh2_bound_covers_every_quoted_deviation(rows):
    """Point 4: the interpolated NBP is 0.044 % from 20.28 K; the stated bound must cover it."""
    row = rows["fuel.lh2_nbp"]
    deviations = [abs(evaluate(c["expr"])) for c in row["checks"] if c["expr"].startswith("100*")]
    assert len(deviations) == 4
    assert max(deviations) > 0.03
    assert max(deviations) < 0.05
    assert "0.03 % or less" not in row["finding"] and "within 0.05 %" in row["finding"]


def test_shear_limit_is_cited_to_its_own_clauses(rows):
    """Point 5: 175/k is S11.3.1.1; 110/k is S11.4.1 and S11.4.2; ABS figures on pp. 34-35."""
    row = rows["hull.s11.permissible_stress"]
    assert "S11.4.1" in row["finding"] and "S11.4.2" in row["finding"]
    assert "S11.4.1" in row["sources"][0]["locator"]
    abs_locators = [
        s["locator"] for rid in ("hull.s11.wave_bm", "hull.s11.wave_sf")
        for s in rows[rid]["sources"] if s["publisher"] == "ABS"
    ]
    assert any("p. 34" in loc for loc in abs_locators)
    assert any("p. 35" in loc for loc in abs_locators)


def test_is_code_upper_limit_is_capped_at_downflooding(rows):
    """Point 6: the 30-40 deg area ends at min(40 deg, downflooding)."""
    from digitalmodel.naval_architecture.reference_constants import IMO_AREA_30_40_MIN

    row = rows["stability.imo_is.part_a_2_2"]
    assert "min(40 deg, downflooding angle)" in " ".join(row["provision"].split())
    values = _check_values(row)
    full = values["0.20*(40 - 30)*3.141592653589793/180"]
    capped = values["0.20*(min(40, 35) - 30)*3.141592653589793/180"]
    assert full >= IMO_AREA_30_40_MIN > capped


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
        check_counts({**empty, "confirmed": np.int32(0)}, [])
    with pytest.raises(TypeError):
        check_counts({k: v for k, v in empty.items() if k != "issue"} | {"issue": None}, [])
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


def test_recompute_refuses_missing_and_non_finite_values():
    assert recompute({"expr": "1.05*1.15", "value": 1.2075}) == (pytest.approx(1.2075), 1.2075)
    with pytest.raises(KeyError):
        recompute({"expr": "1.05*1.15"})  # value column missing
    with pytest.raises(KeyError):
        recompute({"value": 1.0})  # expr column missing
    with pytest.raises(ValueError):
        recompute({"expr": "1.0", "value": float("nan")})
    with pytest.raises(TypeError):
        recompute({"expr": "1.0", "value": np.int32(1)})
    with pytest.raises(TypeError):
        recompute({"expr": "1.0", "value": "1.0"})
