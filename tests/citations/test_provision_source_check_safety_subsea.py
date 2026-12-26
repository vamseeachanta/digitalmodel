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

import ast
import math
import operator
import re
from collections import Counter
from decimal import Decimal, InvalidOperation, Underflow, localcontext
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
MAX_REL_TOL = 0.01
_NAMES = {"sqrt": Decimal.sqrt, "log": Decimal.ln, "log10": Decimal.log10, "min": min, "max": max}
_OPS = {ast.Add: operator.add, ast.Sub: operator.sub, ast.Mult: operator.mul,
        ast.Div: operator.truediv, ast.Pow: operator.pow}


def _text(value) -> bool:
    return isinstance(value, str) and bool(value.strip())


def tally(rows) -> dict[str, int]:
    """Count verdicts; refuse a row without an id or with an unknown verdict."""
    counts = Counter()
    for row in rows:
        if not isinstance(row, dict) or not _text(row.get("id")):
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


def evaluate(expr: str) -> Decimal:
    """Evaluate only the audit's numeric grammar, preserving decimal literals."""
    if not _text(expr):
        raise ValueError("missing numeric expression")

    def visit(node):
        if isinstance(node, ast.Constant) and type(node.value) in (int, float):
            result = Decimal(ast.get_source_segment(expr, node))
        elif isinstance(node, ast.UnaryOp) and isinstance(node.op, (ast.UAdd, ast.USub)):
            operand = visit(node.operand)
            result = -operand if isinstance(node.op, ast.USub) else operand
        elif isinstance(node, ast.BinOp) and type(node.op) in _OPS:
            result = _OPS[type(node.op)](visit(node.left), visit(node.right))
        elif isinstance(node, ast.Call) and isinstance(node.func, ast.Name) and not node.keywords:
            if node.func.id not in _NAMES:
                raise NameError(node.func.id)
            result = _NAMES[node.func.id](*(visit(arg) for arg in node.args))
        else:
            raise ValueError(f"unsupported arithmetic in {expr!r}")
        if not math.isfinite(float(result)) or (result and not float(result)):
            raise ValueError(f"out-of-range result for {expr!r}")
        return result

    try:
        with localcontext() as context:
            context.traps[Underflow] = True
            context.prec = max(50, len(expr))
            return visit(ast.parse(expr, mode="eval").body)
    except (ArithmeticError, SyntaxError, TypeError) as exc:
        raise ValueError(f"invalid arithmetic in {expr!r}") from exc


def is_sharing_host(url: str) -> bool:
    """True when the URL's host is a document-sharing site."""
    host = (urlparse(url).hostname or "").lower()
    return any(h in host for h in SHARING_HOSTS)


class RecordedFloat(float):
    """A YAML float that keeps the text it was written as (``0.00440``, not 0.0044)."""

    def __new__(cls, value, text: str):
        obj = super().__new__(cls, value)
        obj.text = text
        return obj


class ExactLoader(yaml.SafeLoader):
    """SafeLoader whose floats keep their written text, so trailing zeros count."""


def _construct_float(loader, node):
    return RecordedFloat(yaml.SafeLoader.construct_yaml_float(loader, node), loader.construct_scalar(node))


ExactLoader.add_constructor("tag:yaml.org,2002:float", _construct_float)


def load_exact(text: str):
    return yaml.load(text, Loader=ExactLoader)  # noqa: S506 - SafeLoader subclass


def _recorded_number(value) -> Decimal:
    """Preserve the recorded precision for both rounding and comparison."""
    if isinstance(value, (bool, np.bool_)):
        raise TypeError(f"recorded value is a bool: {value!r}")
    if isinstance(value, np.timedelta64):
        raise TypeError("duration is not a recorded number")
    if isinstance(value, (int, np.integer)):
        return Decimal(int(value))
    try:
        if isinstance(value, RecordedFloat):
            text = value.text.strip().replace("_", "")
        elif isinstance(value, (str, float, np.floating, Decimal)):
            text = str(value).strip()
        else:
            raise TypeError("expected numeric scalar")
        number = Decimal(text)
    except (InvalidOperation, TypeError, ValueError) as exc:
        raise ValueError(f"recorded value is not a number: {value!r}") from exc
    if not number.is_finite():
        raise ValueError(f"recorded value is not finite: {value!r}")
    return number


def _half_unit(number: Decimal) -> Decimal:
    return Decimal((0, (5,), number.as_tuple().exponent - 1))


def tolerance(value) -> float:
    """Half a unit in the last written place, including trailing zeros."""
    result = float(_half_unit(_recorded_number(value)))
    if not 0 < result < math.inf:
        raise ValueError("recorded precision outside float range")
    return result


def check_matches(check: dict) -> bool:
    """True when the expression rounds to the recorded value at its precision,
    and that precision is within ``MAX_REL_TOL`` of the result (at least 0.5 for
    an integer result)."""
    for key in ("expr", "value"):
        if key not in check:
            raise ValueError(f"check without {key}: {check!r}")
    value = _recorded_number(check["value"])
    tol = _half_unit(value)
    computed = evaluate(check["expr"])
    if abs(computed - value) > tol:
        return False
    # Precision floor: the recorded precision must be within 1 % of the result, so
    # a coarse value (0.0044 or 0.0 for 0.00438, 1.e+3 for 600) cannot pass by
    # dropping digits. Half a unit (0.5) is always allowed for an integer result.
    limit = Decimal(str(MAX_REL_TOL)) * abs(computed)
    if computed == computed.to_integral_value():
        limit = max(Decimal("0.5"), limit)
    return tol <= limit


def origin(source: dict) -> str:
    """A source's origin: its ``origin`` key, else the first word of its publisher."""
    name = source.get("origin") or source.get("publisher")
    if not isinstance(name, str):
        raise ValueError(f"source without publisher or origin text: {source!r}")
    words = re.findall(r"[A-Za-z0-9&]+", name)
    if not words:
        raise ValueError(f"source without publisher or origin: {source!r}")
    return words[0].lower()


def origins(sources) -> set[str]:
    return {origin(s) for s in sources}


def counted_origins(sources) -> set[str]:
    """Origins that count towards a confirmed verdict: a manufacturer source
    (kind ``manufacturer``, weak) supports a row but is not counted."""
    return origins(s for s in sources if s.get("kind") != "manufacturer")


@pytest.fixture(scope="module")
def audit():
    return load_exact(AUDIT.read_text(encoding="utf-8"))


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
            assert re.fullmatch(r"#[1-9][0-9]*", str(row.get("issue", ""))), row["id"]
        else:
            assert "issue" not in row, row["id"]


def test_confirmed_rows_have_two_sources_of_different_origin(audit):
    for row in audit["provisions"]:
        if row["verdict"] == "confirmed":
            urls = [src["url"].split("#")[0] for src in row["sources"]]
            assert len(set(urls)) == len(urls), row["id"]
            found = counted_origins(row["sources"])
            assert len(found) >= 2, (row["id"], found)


def test_padeye_row_quotes_the_code_locator_and_stays_assumed(rows):
    # Round 4 review point 1: the module docstring cites 'June 2013, sec. 4.2.3
    # and 8', which no public source confirms, and 5Rg for one pad eye has one
    # source (ABS). A clause the code states but no source confirms keeps the
    # row assumed (file header rule).
    row = rows["lifting.padeye.design_load_factors"]
    locator = "June 2013, sec. 4.2.3 and 8"
    code = (REPO / "src/digitalmodel/lifting_lug/padeye_checks.py").read_text(encoding="utf-8")
    assert locator in " ".join(code.split())
    assert locator in row["provision"]
    assert "cites no clause" not in row["finding"]
    assert "confirmed_scope" not in row
    assert row["verdict"] == "assumed"


def test_assumed_rows_say_what_was_tried(audit):
    for row in audit["provisions"]:
        if row["verdict"] == "assumed":
            assert _text(row.get("tried")), row["id"]


def test_files_exist(audit):
    for row in audit["provisions"]:
        files = row["file"] if isinstance(row["file"], list) else [row["file"]]
        for name in files:
            assert (REPO / name).is_file(), (row["id"], name)


def test_sources_are_public_and_well_formed(audit):
    for row in audit["provisions"]:
        for src in row["sources"]:
            parsed = urlparse(src["url"])
            assert parsed.scheme == "https" and parsed.hostname, row["id"]
            assert re.fullmatch(r"[a-z0-9.-]+", parsed.hostname), row["id"]
            assert not is_sharing_host(src["url"]), (row["id"], src["url"])
            assert src["kind"] in KINDS, (row["id"], src["kind"])
            for key in ("title", "publisher", "locator", "value"):
                assert _text(src.get(key)), (row["id"], key)


def test_every_check_recomputes(audit):
    checks = [(r["id"], c) for r in audit["provisions"] for c in r.get("checks", [])]
    assert checks
    for rid, c in checks:
        assert check_matches(c), (rid, c, evaluate(c["expr"]))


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


def test_tolerance_is_exponent_aware():
    assert tolerance(0.00438) == pytest.approx(5e-6)
    assert tolerance(1e-05) == pytest.approx(5e-6)
    assert tolerance("1e-5") == pytest.approx(5e-6)
    assert tolerance(113237.44) == pytest.approx(0.005)
    assert tolerance(0.0) == pytest.approx(0.05)
    assert tolerance(600) == 0.5
    assert tolerance(np.int32(600)) == 0.5
    assert tolerance(np.int64(0)) == 0.5
    assert tolerance(np.float64(1.0638)) == pytest.approx(5e-5)
    for bad in (float("nan"), float("inf"), np.float32("nan"), "abc", None):
        with pytest.raises(ValueError):
            tolerance(bad)
    with pytest.raises(TypeError):
        tolerance(True)


def test_check_mutation_to_a_tiny_value_fails():
    # Review point: recording 0.00001 for 1e-6*8760/2 = 0.00438 must not pass.
    assert check_matches({"expr": "1e-6*8760/2", "value": 0.00438})
    assert not check_matches({"expr": "1e-6*8760/2", "value": 0.00001})
    assert not check_matches({"expr": "1e-6*8760/2", "value": 1e-05})
    assert not check_matches({"expr": "1e-6*8760/2", "value": 0.00437})
    assert check_matches({"expr": "3*7", "value": np.int32(21)})
    assert not check_matches({"expr": "3*7", "value": np.int32(22)})
    with pytest.raises(ValueError):
        check_matches({"expr": "1e-6*8760/2"})
    with pytest.raises(ValueError):
        check_matches({"value": 0.00438})
    with pytest.raises(ValueError):
        check_matches({"expr": "1", "value": float("nan")})


def test_origin_groups_editions_and_publishers():
    # Two editions of one DNV RP and the DNV software manual are one origin.
    dnv = [{"publisher": "DNV"}, {"publisher": "DNV"}, {"publisher": "DNV GL Software"}]
    assert origins(dnv) == {"dnv"}
    assert origins([{"publisher": "IEC (preview hosted by VDE Verlag)"}, {"publisher": "IChemE"}]) == {"iec", "icheme"}
    assert origins([{"publisher": "Elsevier", "origin": "NTNU"}]) == {"ntnu"}
    with pytest.raises(ValueError):
        origin({"title": "no publisher"})
    with pytest.raises(ValueError):
        origin({"publisher": "  "})
    with pytest.raises(ValueError):
        origin({"publisher": float("nan")})


def test_manufacturer_sources_do_not_count_as_an_origin():
    rows = [{"publisher": "ABS", "kind": "publisher"}, {"publisher": "SkyCiv", "kind": "manufacturer"}]
    assert origins(rows) == {"abs", "skyciv"}
    assert counted_origins(rows) == {"abs"}
    assert counted_origins([]) == set()
    assert counted_origins([{"publisher": "UGM"}]) == {"ugm"}  # no kind: counted


# -- written precision survives YAML loading (round 2 review point 1) ---------------


def _loaded_check(value_text: str) -> dict:
    doc = load_exact(f'checks:\n  - {{expr: "1e-6*8760/2", value: {value_text}}}\n')
    return doc["checks"][0]


def test_loader_keeps_written_text():
    c = _loaded_check("0.00440")
    assert isinstance(c["value"], RecordedFloat)
    assert c["value"] == 0.0044 and c["value"].text == "0.00440"
    assert tolerance(c["value"]) == pytest.approx(5e-6)
    assert tolerance(_loaded_check("0.00000")["value"]) == pytest.approx(5e-6)
    assert tolerance(_loaded_check("1.0e-5")["value"]) == pytest.approx(5e-7)
    assert type(_loaded_check("600")["value"]) is int


@pytest.mark.parametrize("written", ["0.00440", "0.00000", "0.00437", "0.0044", "0.0"])
def test_loaded_mutations_are_refused(written):
    # Each mutation misses the rounding interval or fails the precision floor.
    assert not check_matches(_loaded_check(written))


def test_loaded_true_value_passes():
    assert check_matches(_loaded_check("0.00438"))
    assert check_matches(_loaded_check("4.38e-3"))


def test_loaded_nan_inf_refused():
    for written in (".nan", ".inf", "-.inf"):
        with pytest.raises(ValueError):
            check_matches(_loaded_check(written))


def test_audit_file_mutations_are_refused():
    # The reviewer's repro, applied to the real audit text in memory.
    text = AUDIT.read_text(encoding="utf-8")
    target = 'expr: "1e-6*8760/2", value: 0.00438}'
    assert text.count(target) == 1
    for written in ("0.00440", "0.00000"):
        doc = load_exact(text.replace(target, f'expr: "1e-6*8760/2", value: {written}}}'))
        checks = [c for r in doc["provisions"] for c in r.get("checks", []) if c["expr"] == "1e-6*8760/2"]
        assert len(checks) == 1
        assert not check_matches(checks[0]), written


def test_precision_floor():
    # 0.0878 recorded as 0.088: half-ulp 0.0005 is 0.57 % of the result, allowed.
    assert check_matches({"expr": "(1025.9-1025)/1025*100", "value": 0.088})
    # recorded as 0.09: half-ulp 0.005 is 5.7 %, refused although it rounds.
    assert not check_matches({"expr": "(1025.9-1025)/1025*100", "value": 0.09})
    # integer and zero results keep the plain rounding rule.
    assert check_matches({"expr": "3*7", "value": 21})
    assert check_matches({"expr": "1 + (-1)", "value": 0.0})
    assert check_matches({"expr": "1 + (-1)", "value": np.int32(0)})
    assert check_matches({"expr": "10*60", "value": 600})
    assert check_matches({"expr": "10*60", "value": np.int32(600)})
    assert check_matches({"expr": "10*60", "value": 600.0})
    assert check_matches({"expr": "8760", "value": 8.76e3})
    assert not check_matches({"expr": "10*60", "value": "1.e+3"})
    assert not check_matches({"expr": "8760", "value": "1e4"})


@pytest.mark.parametrize(
    ("expr", "written"),
    [("10*60", "1.e+3"), ("3*7", "0.e+2"), ("8760", "1.e+4"), ("10*60", "6e2"), ("3*7", "2e1")],
)
def test_integer_result_in_exponent_form_is_refused(expr, written):
    # Round 3 review point 2: an integer result skipped the 1 % floor, so 600
    # recorded as 1.e+3 (half-ulp 500) passed. The floor now holds for integers
    # too, with half a unit (0.5) always allowed.
    assert not check_matches(_loaded_check(written) | {"expr": expr})


def test_audit_file_integer_exponent_mutation_is_refused():
    text = AUDIT.read_text(encoding="utf-8")
    target = 'expr: "1e-6*8760/2", value: 0.00438}'
    doc = load_exact(text.replace(target, 'expr: "10*60", value: 1.e+3}'))
    checks = [c for r in doc["provisions"] for c in r.get("checks", []) if c["expr"] == "10*60"]
    assert len(checks) == 1 and not check_matches(checks[0])


def test_technical_safety_register_coverage(rows):
    criteria = yaml.safe_load((REPO / REGISTERS[0]).read_text(encoding="utf-8"))
    values = criteria["editions"]["s_dp_001_1996_rev2"]["values"]
    for key in values:
        suffix = "jet_fire_peak" if key == "jet_peak" else key
        assert f"safety.sdp001.{suffix}" in rows
    for key in ("blowdown_inventory_threshold", "unmanned_exemption_volume", "manual_blowdown_start_delay"):
        row = rows[f"safety.sdp001.{key}"]
        assert row["verdict"] == "assumed" and row["tried"]
        assert f"{values[key]['value']:g} {values[key]['unit']}" in row["provision"]


def test_bpcs_uses_current_register_clause(rows):
    register = yaml.safe_load((REPO / REGISTERS[2]).read_text(encoding="utf-8"))
    cap = register["editions"]["iec_61511_1_2016"]["values"]["bpcs_max_rrf"]
    row = rows["safety.iec61511.bpcs_max_rrf"]
    assert cap["citation"]["clause"] in row["provision"]
    assert "#6466" in row["finding"] and "#6192" in row["finding"]
    assert row["verdict"] != "issue"


def test_f101_tracks_checked_basis_without_counting_editions_twice(rows):
    row = rows["integrity.f101.h1_combined"]
    code = (REPO / row["file"]).read_text(encoding="utf-8")
    basis = "DNV-RP-F101 (October 2010) Sec. 4.3"
    assert basis in code and basis in row["provision"]
    assert "never reports a pass" not in row["provision"]
    assert "#7065" in row["finding"] and "2015" in row["finding"]
    assert row["verdict"] == "assumed"
    assert counted_origins(row["sources"]) == {"dnv"}


def test_collision_energies_include_effective_mass(rows):
    row = rows["safety.sdp001.supply_vessel_collision_energy"]
    assert [c["value"] for c in row["checks"]] == [10, 14, 11]


@pytest.mark.parametrize("expr", ["True", "'1'", "1 == 1", "min(1, 1e400)", "1e-400", "1 .real"])
def test_only_finite_numeric_arithmetic_is_allowed(expr):
    with pytest.raises(ValueError):
        evaluate(expr)


@pytest.mark.parametrize(("expr", "value"), [
    ("9007199254740992", 9007199254740993),
    ("9007199254740993", 9007199254740992),
    ("1", "1.000000000000000000001"),
    ("0", "1e-400"),
])
def test_distinct_recordings_cannot_collapse_to_one_float(expr, value):
    assert not check_matches({"expr": expr, "value": value})


def test_rounding_and_precision_limits():
    assert check_matches({"expr": "50.5", "value": 50})
    assert check_matches({"expr": "-50.5", "value": -50})
    assert not check_matches({"expr": "49.5", "value": 50})
    assert not check_matches({"expr": "50.5000000001", "value": 50})
    assert check_matches({"expr": "0.5", "value": "0.50"})
    assert evaluate("max(log(1), log10(100), sqrt(9))") == 3


@pytest.mark.parametrize("bad", [True, float("nan"), -1, " "])
def test_non_text_and_blank_ids_are_refused(bad):
    with pytest.raises(ValueError):
        tally([{"id": bad, "verdict": "assumed"}])


@pytest.mark.parametrize(("key", "bad"), [
    ("url", "https://"), ("url", "https:///missing"), ("url", "https://%73cribd.com/"),
    ("locator", None), ("title", False), ("value", float("nan")), ("publisher", []),
])
def test_missing_source_evidence_is_refused(key, bad):
    src = dict(url="https://www.nist.gov/", kind="government", publisher="NIST",
               title="SP 811", locator="Appendix B.8", value="9.80665 m/s2")
    with pytest.raises(AssertionError):
        test_sources_are_public_and_well_formed(
            {"provisions": [{"id": "gravity", "sources": [src | {key: bad}]}]}
        )


def test_same_publication_cannot_supply_two_origins():
    source = dict(url="https://www.nist.gov/", kind="government", publisher="NIST")
    row = dict(id="gravity", verdict="confirmed", sources=[source, source | {"publisher": "Other"}])
    with pytest.raises(AssertionError):
        test_confirmed_rows_have_two_sources_of_different_origin({"provisions": [row]})


def test_issue_and_attempt_need_evidence():
    with pytest.raises(AssertionError):
        test_issue_rows_name_an_issue_and_others_do_not(
            {"provisions": [{"id": "a", "verdict": "issue", "issue": "#"}]}
        )
    with pytest.raises(AssertionError):
        test_assumed_rows_say_what_was_tried(
            {"provisions": [{"id": "a", "verdict": "assumed", "tried": " ", "finding": "unknown"}]}
        )


def test_extreme_exponents_cannot_silently_zero_or_inflate_tolerance():
    with pytest.raises(ValueError):
        evaluate("2**-100000000")
    for value in ("1e-400", "1e400"):
        with pytest.raises(ValueError):
            tolerance(value)
