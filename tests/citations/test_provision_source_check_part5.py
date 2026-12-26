"""Consistency of the multi-source provision check, part 5.

``docs/standards/code-provision-source-check-process-thermal-corrosion-economics.yaml``
records a verdict per provision. These tests keep the recorded counts equal to
the rows and recompute every arithmetic ``checks`` entry. They also tie the
recorded code values to the package, so that a later change to a number makes
the record fail rather than go stale. They do not test the package's
engineering results.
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
AUDIT = REPO / "docs" / "standards" / "code-provision-source-check-process-thermal-corrosion-economics.yaml"
VERDICTS = ("confirmed", "issue", "assumed")
_NAMES = {"sqrt": math.sqrt, "log": math.log, "log10": math.log10, "min": min, "max": max}


def tally(rows) -> dict[str, int]:
    """Count verdicts; refuse a row without an id or with an unknown verdict."""
    counts = Counter()
    for row in rows:
        if not isinstance(row, dict) or not row.get("id"):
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


def evaluate(expr: str) -> float:
    """Evaluate a check expression with arithmetic and math names only."""
    value = float(eval(expr, {"__builtins__": {}}, dict(_NAMES)))  # noqa: S307 - repo-owned text
    if not math.isfinite(value):
        raise ValueError(f"non-finite result for {expr!r}")
    return value


class _Written(float):
    """A YAML number that keeps the text it was written as (-8.480 keeps 3 decimals)."""

    text: str


class _Loader(yaml.SafeLoader):
    pass


def _construct_float(loader, node):
    number = _Written(loader.construct_yaml_float(node))
    number.text = node.value
    return number


_Loader.add_constructor("tag:yaml.org,2002:float", _construct_float)


def load_audit_text(text: str):
    """Load the record; numbers keep their written text for the check tolerance."""
    return yaml.load(text, Loader=_Loader)  # noqa: S506 - SafeLoader subclass


def _decimals(value) -> int:
    """Decimal places as written (trailing zeros count); refuse NaN and inf."""
    if isinstance(value, (int, np.integer)) and not isinstance(value, bool):
        return 0
    text = getattr(value, "text", None) or repr(float(value))
    number = Decimal(text.replace("_", ""))
    if not number.is_finite():
        raise ValueError(f"non-finite check value {value!r}")
    return max(-number.as_tuple().exponent, 0)


def check_matches(expr: str, value) -> bool:
    """True when expr rounds to value at the decimals written."""
    return abs(evaluate(expr) - float(value)) <= 0.5 * 10 ** -_decimals(value)


@pytest.fixture(scope="module")
def audit():
    return load_audit_text(AUDIT.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def rows(audit):
    return {r["id"]: r for r in audit["provisions"]}


def test_ids_unique(audit):
    ids = [r["id"] for r in audit["provisions"]]
    assert len(ids) == len(set(ids))


def test_meta_counts_match_rows(audit):
    check_counts(audit["meta"]["counts"], audit["provisions"])


def test_every_row_names_an_existing_file(audit):
    for row in audit["provisions"]:
        assert (REPO / row["file"]).is_file(), row["id"]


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


def test_assumed_rows_say_what_was_tried_or_found(audit):
    for row in audit["provisions"]:
        if row["verdict"] == "assumed":
            assert row.get("tried") or row.get("finding"), row["id"]


def test_every_check_recomputes(audit):
    checks = [(r["id"], c) for r in audit["provisions"] for c in r.get("checks", [])]
    assert len(checks) >= 25
    for rid, c in checks:
        assert check_matches(c["expr"], c["value"]), (rid, c, evaluate(c["expr"]))


def test_no_unofficial_hosts(audit):
    banned = ("scribd.", "studylib.", "academia.edu", "slideshare.", "law.resource.org",
              "everyspec.", "groups.google.")
    for row in audit["provisions"]:
        for src in row.get("sources", []):
            assert not any(b in src["url"] for b in banned), (row["id"], src["url"])


# -- the recorded values are the package's values -------------------------------


def test_water_material_values_match_code(rows):
    from digitalmodel.water_pipelines.rising_main import HW_SI_CONSTANT, MATERIALS, WATER_20C

    # Issue #6182 moved PVC nu 0.38 -> 0.45 and ductile iron E 170 -> 172 GPa.
    assert MATERIALS["pvc"].poisson_ratio == 0.45
    assert MATERIALS["pvc"].elastic_modulus == 3.0e9
    assert MATERIALS["ductile_iron"].elastic_modulus == 172e9
    assert MATERIALS["ductile_iron"].poisson_ratio == 0.28
    assert MATERIALS["steel"].elastic_modulus == 207e9
    assert MATERIALS["steel"].poisson_ratio == 0.30
    assert MATERIALS["pe"].elastic_modulus == 1.0e9
    assert MATERIALS["pe"].poisson_ratio == 0.45
    assert WATER_20C.bulk_modulus == 2.19e9
    assert HW_SI_CONSTANT == 10.67
    assert rows["water.material.pvc_poisson"]["issue"] == "#6182"
    assert rows["water.material.ductile_iron_modulus"]["issue"] == "#6182"
    for rid in ("water.material.pvc_poisson", "water.material.ductile_iron_modulus"):
        assert "#6182" in rows[rid]["resolved"]


def test_scope_credits_sources_only_for_values_they_give():
    # Bentley Table 14-2 gives PVC 3.3 GPa and Sydney Water 2.40-3.50 GPa, so
    # neither source may be credited with the 3.0 GPa PVC modulus; they back
    # the ductile-iron modulus and the PVC Poisson's ratio only.
    text = (REPO / "docs" / "domains" / "pipelines" / "water" / "scope.md").read_text(encoding="utf-8")
    line = next(ln for ln in text.splitlines() if ln.startswith("Material moduli in `MATERIALS`"))
    typical, _, credited = line.partition("Table 14-2")[0].partition("in design. ")
    assert "PVC-U 3.0 GPa" in typical and "**assumed**" in typical
    assert "3.0 GPa" not in credited
    assert "ductile-iron modulus and the PVC Poisson's ratio (0.45)" in credited


def test_wave_speed_checks_match_the_module(rows):
    from digitalmodel.water_pipelines.rising_main import korteweg_wave_speed, restraint_factor

    for nu, rec in ((0.38, 446.7), (0.45, 461.2)):
        a = korteweg_wave_speed(0.16, 0.01, 3.0e9, c1=restraint_factor("anchored_throughout", nu))
        assert a == pytest.approx(rec, abs=0.05)
    assert rows["water.material.pvc_poisson"]["checks"][0]["value"] == 446.7


def test_b31_limits_match_code():
    from digitalmodel.process_piping import b31_wall_thickness as b

    assert b.B31_4_MAX_DESIGN_FACTOR == 0.72
    assert b.B31_8_MAX_DESIGN_FACTOR == 0.80
    assert b.B31_1_TENSILE_DIVISOR == 3.5


@pytest.mark.parametrize(
    "family, rid",
    [
        ("gypsum", "chem.scale.gypsum_pksp_25c"),
        ("anhydrite", "chem.scale.anhydrite_pksp_25c"),
        ("barite", "chem.scale.barite_pksp_25c"),
        ("celestite", "chem.scale.celestite_pksp_25c"),
    ],
)
def test_sulfate_anchor_checks_match_the_coefficients(rows, family, rid):
    from digitalmodel.production_chemistry.scale_si import DEFAULT_COEFFICIENTS

    recorded = rows[rid]["checks"][0]["value"]
    assert DEFAULT_COEFFICIENTS[family].value(77.0, 14.7, 0.0) == pytest.approx(recorded, abs=5e-4)


def test_basis_records_point_to_the_audit():
    wikis = REPO / "src" / "digitalmodel" / "process_piping" / "basis" / "wikis"
    for name in ("asme-b31-1.md", "asme-b31-3.md", "asme-b31-4.md", "asme-b31-8.md", "asme-b16-5.md"):
        assert AUDIT.name in (wikis / name).read_text(encoding="utf-8"), name


# -- unusual inputs to the helpers ------------------------------------------------


def test_tally_refuses_missing_verdict_and_missing_id():
    with pytest.raises(ValueError):
        tally([{"id": "a"}])
    with pytest.raises(ValueError):
        tally([{"verdict": "assumed"}])
    with pytest.raises(ValueError):
        tally([{"id": "a", "verdict": float("nan")}])
    with pytest.raises(ValueError):
        tally([{"id": "a", "verdict": ["assumed"]}])


def test_tally_empty_and_numpy_int_counts():
    empty = {"provisions": 0, "confirmed": 0, "issue": 0, "assumed": 0}
    assert tally([]) == empty
    check_counts(empty, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "provisions": np.int32(0)}, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "issue": float("nan")}, [])
    with pytest.raises(TypeError):
        check_counts({**empty, "confirmed": True}, [])
    with pytest.raises(ValueError):
        check_counts(empty, [{"id": "a", "verdict": "issue"}])


def test_evaluate_refuses_nan_zero_division_and_names():
    with pytest.raises(ValueError):
        evaluate("1e400*0")
    with pytest.raises(ZeroDivisionError):
        evaluate("1/0")
    with pytest.raises(NameError):
        evaluate("__import__('os')")
    assert evaluate("min(0.5*12, 10)") == 6.0
    assert evaluate("0") == 0.0


def test_check_tolerance_keeps_the_written_trailing_zero():
    data = load_audit_text("value: -8.480\nother: 446.7\nsci: 1.0e-6\nn: 6\n")
    assert _decimals(data["value"]) == 3
    assert _decimals(data["other"]) == 1
    assert _decimals(data["sci"]) == 7
    assert _decimals(data["n"]) == 0
    assert check_matches("1.8487-10.3288", data["value"])
    assert not check_matches("-8.476", data["value"])


def test_check_tolerance_refuses_nan_and_numpy_values():
    with pytest.raises(ValueError):
        check_matches("1", float("nan"))
    with pytest.raises(ValueError):
        _decimals(float("nan"))
    assert _decimals(np.int32(6)) == 0
    assert _decimals(np.float64(0.5)) == 1


# -- carbonate row: LLNL pKH on the bar basis, and the USGS manual edition -----------


def _rounds_to(expr: str, target: float, places: int) -> bool:
    return round(evaluate(expr), places) == target


def test_carbonate_row_checks_llnl_pkh_on_the_bar_basis(rows):
    row = rows["chem.scale.carbonate_constants_25c"]
    bar = [c for c in row["checks"] if "7.8136" in c["expr"] and "log10(1.01325)" in c["expr"]]
    assert bar, "no converted LLNL pKH check"
    assert all(_rounds_to(c["expr"], 1.47, 2) for c in bar)
    analytic_bar = [c for c in row["checks"] if "-8.5938e+1" in c["expr"] and "log10(1.01325)" in c["expr"]]
    assert analytic_bar and all(_rounds_to(c["expr"], 1.47, 2) for c in analytic_bar)
    assert row["verdict"] == "assumed"
    assert "only pK2" not in row["finding"]
    assert "pK2 only" not in row["finding"]


def test_carbonate_row_cites_the_1999_version_2_manual(rows):
    srcs = rows["chem.scale.carbonate_constants_25c"]["sources"]
    eqs = [s for s in srcs if "final-10.html" in s["url"]]
    assert len(eqs) == 1
    assert eqs[0]["year"] == 1999
    assert "Version 2" in eqs[0]["title"] and "99-4259" in eqs[0]["title"]
    assert any(s["year"] == 2013 and "GAS_PHASE" in s["title"] for s in srcs)


def test_rounds_to_handles_numpy_and_nan():
    assert _rounds_to("1.4746", np.float64(1.47), 2)
    assert not _rounds_to("1.4633", 1.47, 2)
    assert not _rounds_to("1.47", float("nan"), 2)
    assert _rounds_to("6", np.int32(6), 0)
