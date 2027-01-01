"""Executable content checks for the legacy diffraction knowledge pack."""

import json
import re
import subprocess
import sys
import tomllib
from functools import lru_cache
from pathlib import Path

import pytest

from digitalmodel.legacy_evidence import read_evidence

ROOT = Path(__file__).resolve().parents[4]
DOCS = ROOT / "src/digitalmodel/solvers/orcawave/docs"
PACK = DOCS / "agent-pack.md"
CITATION = re.compile(r"\[([^\]\n]+):L(\d+)-L(\d+)\]")


@lru_cache(maxsize=None)
def source_at(revision, path):
    try:
        source = read_evidence(ROOT, revision, path)
        assert isinstance(source, bytes), "Citation source must be bytes"
        return source.decode("utf-8")
    except (ValueError, FileNotFoundError) as error:
        pytest.fail(
            f"Citation source unavailable: {path} at {revision} ({error}). "
            "Verification requires main ancestry or an exact frozen legacy claim.",
            pytrace=False,
        )


def read_pinned_source(pack, reference):
    pin = re.search(r"^\| Code revision \| `([0-9a-f]{40})`", pack, re.MULTILINE)
    assert pin, "pack needs a code revision"
    path, explicit, revision = reference.partition("@")
    return source_at(revision if explicit else pin[1], path)


def citation_text(text, read_source):
    """Validate every ranged citation and return its pinned source text."""
    cited = []
    for reference, start, end in CITATION.findall(text):
        lines = read_source(reference).splitlines()
        assert 1 <= int(start) <= int(end) <= len(lines), f"invalid citation: {reference}"
        cited.append((reference, "\n".join(lines[int(start) - 1:int(end)])))
    assert cited, "evidence needs a ranged citation"
    return cited


def check_evidence(pack, prefix, reference, tokens, read_source):
    """Require the expected claim tokens in the cited file, at its audit pin."""
    row, = [line for line in pack.splitlines() if line.startswith(prefix)]
    evidence = "\n".join(text for ref, text in citation_text(row, read_source)
                         if ref == reference)
    for token in tokens:
        assert token in evidence, f"uncited dependency or setting: {token}"


def check_dependency_citation(pack, pyproject):
    project = tomllib.loads(pyproject)["project"]
    tokens = [f'requires-python = "{project["requires-python"]}"']
    for name in ("pyyaml", "numpy", "pandas", "h5py"):
        dependency, = [item for item in project["dependencies"]
                       if re.split(r"[<>=!~\[]", item)[0].lower() == name]
        tokens.append(f'"{dependency}"')
    check_evidence(pack, "| Python, PyYAML,", "pyproject.toml", tokens,
                   lambda ref: pyproject if ref == "pyproject.toml" else read_pinned_source(pack, ref))


def test_dependency_citation_content():
    pack = PACK.read_text(encoding="utf-8")
    check_dependency_citation(pack, read_pinned_source(pack, "pyproject.toml"))


def test_all_citation_ranges_at_pins():
    pack = PACK.read_text(encoding="utf-8")
    citation_text(pack, lambda ref: read_pinned_source(pack, ref))


def test_reproduction_citation_content():
    pack = PACK.read_text(encoding="utf-8")
    reader = lambda ref: read_pinned_source(pack, ref)
    project = tomllib.loads(reader("pyproject.toml"))["project"]
    check_evidence(pack, "Reproduction form:", "pyproject.toml",
                   ["test = [", *[f'"{dep}"' for dep in project["optional-dependencies"]["test"]
                                   if dep.startswith("pytest")]], reader)
    check_evidence(pack, "Reproduction form:", "pytest.ini",
                   ["--strict-markers", "--import-mode=importlib"], reader)


@pytest.mark.parametrize("reference,replacement,token", [
    ("pyproject.toml", "L5-L9", "test = ["),
    ("pytest.ini", "L1-L4", "--strict-markers"),
])
def test_reproduction_wrong_citation_is_rejected(reference, replacement, token):
    pack = PACK.read_text(encoding="utf-8")
    broken = re.sub(rf"\[{re.escape(reference)}:L\d+-L\d+\]",
                    f"[{reference}:{replacement}]", pack)
    with pytest.raises(AssertionError, match="uncited"):
        check_evidence(broken, "Reproduction form:", reference, [token],
                       lambda ref: read_pinned_source(broken, ref))


@pytest.mark.parametrize("start,end", [(0, 1), (2, 1), (1, 3)])
def test_invalid_citation_range_is_rejected(start, end):
    with pytest.raises(AssertionError, match="invalid citation"):
        citation_text(f"[example.py:L{start}-L{end}]", lambda ref: "one\ntwo\n")


def test_citation_revision_selection(monkeypatch):
    pack = PACK.read_text(encoding="utf-8")
    code_pin = re.search(r"^\| Code revision \| `([0-9a-f]{40})`", pack, re.MULTILINE)[1]
    calls = []

    def record_source(revision, path):
        calls.append((revision, path))
        return "pinned evidence"

    monkeypatch.setattr(sys.modules[__name__], "source_at", record_source)
    assert read_pinned_source(pack, "example.py") == "pinned evidence"
    assert read_pinned_source(pack, "example.py@explicit") == "pinned evidence"
    assert calls == [(code_pin, "example.py"), ("explicit", "example.py")]


def test_metadata_only_citation_is_rejected():
    pack = PACK.read_text(encoding="utf-8")
    broken = re.sub(r"\[pyproject.toml:L\d+-L\d+\]", "[pyproject.toml:L5-L9]", pack)
    with pytest.raises(AssertionError):
        check_dependency_citation(broken, read_pinned_source(pack, "pyproject.toml"))


def test_python_requirement_alone_does_not_cite_dependencies():
    pack = PACK.read_text(encoding="utf-8")
    broken = re.sub(r"\[pyproject.toml:L\d+-L\d+\]", "[pyproject.toml:L10-L10]", pack)
    with pytest.raises(AssertionError, match="uncited dependency"):
        check_dependency_citation(broken, read_pinned_source(pack, "pyproject.toml"))


def check_dispositions(pack, dispositions):
    rows = re.findall(r"^\| (S\d{3}) \| (.+)$", pack, flags=re.MULTILINE)
    assert rows
    assert len(rows) == len({key for key, _ in rows}), "duplicate failure row"
    assert set(dispositions) == {key for key, _ in rows}, "undisposed or stale rows"
    for key, text in rows:
        record = dispositions[key]
        assert record["status"] in {"deferred", "fail-closed", "benign", "fixed", "test-only"}
        symptom = text.split(" | ")[0]
        reason = CITATION.sub("", symptom).strip()
        assert record["reason"] == reason, f"stale reason: {key}"
        assert re.fullmatch(r"#\d+", record["issue"])
        # Every disposition remains bound to the package function/output evidence.
        assert "src/digitalmodel/solvers/orcawave/" in text or key == "S095"


def test_g0_control_dispositions():
    check_dispositions(PACK.read_text(encoding="utf-8"),
                       json.loads((DOCS / "gate-dispositions.json").read_text(encoding="utf-8")))


def test_g0_control_missing_disposition_is_rejected():
    pack = PACK.read_text(encoding="utf-8")
    records = json.loads((DOCS / "gate-dispositions.json").read_text(encoding="utf-8"))
    del records["S001"]
    with pytest.raises(AssertionError, match="undisposed"):
        check_dispositions(pack, records)


def test_g0_control_stale_reason_is_rejected():
    pack = PACK.read_text(encoding="utf-8")
    records = json.loads((DOCS / "gate-dispositions.json").read_text(encoding="utf-8"))
    records["S001"]["reason"] = "Outdated explanation."
    with pytest.raises(AssertionError, match="stale reason: S001"):
        check_dispositions(pack, records)


def check_resolution_citations(pack):
    # A citation without @revision resolves at the pack's Code revision pin,
    # which predates every "Resolved on main" fix. Such a citation must be
    # followed in its row by the main revision that holds the fixed lines.
    for key, text in re.findall(r"^\| (S\d{3}) \| (.+)$", pack, flags=re.MULTILINE):
        symptom = text.split(" | ")[0]
        found = re.search(r"[Rr]esolved on main", symptom)
        if not found:
            continue
        tail = symptom[found.start():]
        for match in CITATION.finditer(tail):
            if "@" in match.group(1):
                continue
            assert re.search(r"\(main [0-9a-f]{7,40}\)", tail[match.end():]), (
                f"resolution citation without main revision: {key}")


def test_resolution_citations_name_main_revision():
    check_resolution_citations(PACK.read_text(encoding="utf-8"))


def test_resolution_citation_without_revision_is_rejected():
    pack = PACK.read_text(encoding="utf-8")
    broken = pack.replace(
        "the JSON results (test_zero_length_edge_aspect_ratio_unbounded).",
        "the JSON results. [src/digitalmodel/solvers/orcawave/diffraction/scripts/"
        "validate_geometry.py:L306-L317]")
    assert broken != pack
    with pytest.raises(AssertionError, match="without main revision: S083"):
        check_resolution_citations(broken)


@pytest.mark.parametrize("workflow,job", [
    ("quality-gates-by-domain.yml", "domain-tests"),
    ("full-matrix-sweep.yml", "sweep-tests"),
])
def test_citation_checks_fetch_pinned_history(workflow, job):
    import yaml

    config = yaml.safe_load((ROOT / ".github/workflows" / workflow).read_text())
    checkout, = [step for step in config["jobs"][job]["steps"]
                 if step.get("uses", "").startswith("actions/checkout@")]
    assert checkout.get("with", {}).get("fetch-depth") == 0, (
        "Citation checks need the pinned source history, including map revisions"
    )


def test_missing_citation_history_reports_recovery(tmp_path, monkeypatch):
    monkeypatch.setattr(sys.modules[__name__], "ROOT", tmp_path)
    with pytest.raises(pytest.fail.Exception, match="main ancestry or an exact frozen legacy claim"):
        source_at("0" * 40, "pyproject.toml")


@pytest.mark.parametrize("locale_encoding", ["cp1252", "ascii"])
def test_citation_source_uses_utf8_under_other_locales(monkeypatch, locale_encoding):
    pack = PACK.read_text(encoding="utf-8")
    pin = re.search(r"^\| Code revision \| `([0-9a-f]{40})`", pack, re.MULTILINE)[1]
    path = "docs/domains/orcawave/L01_aqwa_benchmark/SESSION_SUMMARY.md"
    expected = read_evidence(ROOT, pin, path).decode("utf-8")
    assert not expected.isascii(), "regression needs non-ASCII citation evidence"
    monkeypatch.setattr(subprocess, "_text_encoding", lambda: locale_encoding)
    assert source_at.__wrapped__(pin, path) == expected


def test_citation_source_rejects_non_text_output(monkeypatch):
    monkeypatch.setattr(sys.modules[__name__], "read_evidence", lambda *args: None)
    with pytest.raises(AssertionError, match="Citation source must be bytes"):
        source_at.__wrapped__("unused", "example.py")


# Issue 2738: a row is `fixed` only when a solver-free regression in
# test_pack_gates.py exercises the corrected behaviour named in its reason.
FIXED_REGRESSIONS = {
    "S006": ("test_g5_dry_run_does_not_record_solver_execution",
             "test_g5_failed_run_clears_stale_solver_execution"),
    "S009": ("test_g5_state_refuses_incomplete_results", "test_quality_state_matches_checks"),
    "S017": ("test_uncomputed_checks_never_pass",),
    "S018": ("test_uncomputed_checks_never_pass",),
    "S019": ("test_uncomputed_checks_never_pass",),
    "S020": ("test_uncomputed_checks_never_pass",),
    "S021": ("test_final_report_duration_not_recorded_without_start_time",),
    "S022": ("test_final_report_heading_count_from_configured_grid",
             "test_final_report_heading_count_refuses_unusable_grid"),
    "S011": ("test_g0_geometry_setting_refused_before_subprocess",),
    "S012": ("test_g0_geometry_setting_refused_before_subprocess",),
    "S013": ("test_g0_geometry_without_usable_results_fails",
             "test_g0_geometry_stale_results_do_not_count",
             "test_g0_geometry_overlapping_runs_keep_own_scores",
             "test_g0_geometry_disappearing_old_result_fails_closed"),
    "S033": ("test_g0_components_missing_sources_rejected_before_allocation",),
    "S034": ("test_g0_components_missing_sources_rejected_before_allocation",),
    "S073": ("test_g0_geometry_absence_refused_before_work",),
    "S074": ("test_geometry_results_are_transactional",),
    "S076": ("test_g0_geometry_absence_refused_before_work",
             "test_geometry_results_are_transactional"),
    "S083": ("test_zero_length_edge_aspect_ratio_unbounded",),
    "S084": ("test_orientation_reported_beside_absolute_volume",
             "test_orientation_checked_per_shell",
             "test_orientation_shells_touching_at_vertex",
             "test_orientation_in_report_and_json"),
    "S085": ("test_duplicate_vertices_use_topology_context",),
}


def check_fixed_rows(dispositions, gate_tests):
    fixed = {key for key, record in dispositions.items() if record["status"] == "fixed"}
    assert fixed == set(FIXED_REGRESSIONS), f"fixed rows without a bound regression: {fixed ^ set(FIXED_REGRESSIONS)}"
    for key in sorted(fixed):
        assert "Resolved on main" in dispositions[key]["reason"], f"fixed row lacks resolution: {key}"
        for name in FIXED_REGRESSIONS[key]:
            assert re.search(rf"^def {name}\(", gate_tests, re.MULTILINE), f"missing regression {name} for {key}"
    for key, record in dispositions.items():
        if record["status"] == "deferred":
            assert "Resolved on main:" not in record["reason"], f"resolved row still deferred: {key}"


def _gate_inputs():
    records = json.loads((DOCS / "gate-dispositions.json").read_text(encoding="utf-8"))
    gate_tests = (Path(__file__).parent / "test_pack_gates.py").read_text(encoding="utf-8")
    return records, gate_tests


def test_fixed_dispositions_are_bound_to_regressions():
    check_fixed_rows(*_gate_inputs())


def test_resolved_row_left_deferred_is_rejected():
    records, gate_tests = _gate_inputs()
    records["S009"]["status"] = "deferred"
    with pytest.raises(AssertionError, match="fixed rows without a bound regression"):
        check_fixed_rows(records, gate_tests)


def test_deferred_row_claiming_resolution_is_rejected(monkeypatch):
    records, gate_tests = _gate_inputs()
    records["S009"]["status"] = "deferred"
    monkeypatch.delitem(FIXED_REGRESSIONS, "S009")
    with pytest.raises(AssertionError, match="resolved row still deferred: S009"):
        check_fixed_rows(records, gate_tests)


def test_fixed_row_without_regression_is_rejected():
    records, gate_tests = _gate_inputs()
    gate_tests = gate_tests.replace("def test_uncomputed_checks_never_pass(", "def renamed(")
    with pytest.raises(AssertionError, match="missing regression test_uncomputed_checks_never_pass"):
        check_fixed_rows(records, gate_tests)
