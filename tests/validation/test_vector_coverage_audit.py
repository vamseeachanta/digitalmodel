"""Tests for the offline test-vector coverage auditor (issue 161)."""

import importlib.util
import json
import pathlib
import socket
import sys

import yaml

REPO = pathlib.Path(__file__).resolve().parents[2]
SCRIPT = REPO / "scripts" / "validation" / "audit_test_vector_coverage.py"
FIXTURES = REPO / "tests" / "fixtures" / "test_vectors"


def _load():
    spec = importlib.util.spec_from_file_location("audit_test_vector_coverage", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


audit_mod = _load()

COMPLETE = {
    "id": "lit_1",
    "description": "SECRET-DESCRIPTION",
    "inputs": {"a": 1.0},
    "input_units": {"a": "m"},
    "outputs": {"b": 2.0},
    "output_units": {"b": "N"},
    "absolute_tolerance": {"b": 0.1},
    "tolerance_basis": "half the last printed place",
    "source_url": "https://example.org/book.pdf",
    "source_version": "2020",
    "printed_page": "5-3",
    "notes": "SECRET-NOTE",
    "use_as_test": True,
}


def _write(root, rel, data):
    path = root / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")


def _tree(root):
    _write(root, "structural/book.yaml", {
        "source_type": "textbook",
        "worked_examples": [
            COMPLETE,
            {**COMPLETE, "id": "lit_2", "printed_page": None},   # no page or table
            {**COMPLETE, "id": "lit_3", "use_as_test": "yes"},   # nonboolean flag
        ],
    })
    _write(root, "hydrodynamics/calc.yaml", {
        "source_type": "python",
        "worked_examples": [
            {**COMPLETE, "id": "lit_1"},                          # duplicate explicit ID
            {k: v for k, v in COMPLETE.items() if k != "id"},     # missing ID
            {k: v for k, v in COMPLETE.items()
             if k not in ("absolute_tolerance", "tolerance_basis")} | {"id": "no_tol"},
        ],
    })
    _write(root, "misc/broken.yaml", {"source_type": "standard", "worked_examples": {"x": 1}})
    _write(root, "shared_parameters.yaml", {  # the tracked file's list form
        "physical_constants": [{"symbol": "g", "unit": "m/s2", "notes": "SECRET-NOTE"}],
        "material_properties": [{"symbol": "E", "value": 2.1e11}],
    })
    _write(root, "document_intelligence/high-value-sources.yaml",
           {"domains": {"structural": [{"path": "/private/x.pdf"}], "hydrodynamics": []}})


def test_synthetic_counts_and_diagnostics(tmp_path):
    _tree(tmp_path)
    summary = audit_mod.audit(tmp_path)
    totals = summary["totals"]
    assert totals["files"] == 5
    assert totals["records_encountered"] == 6
    assert totals["test_enabled"] == 5
    # Duplicate explicit IDs leave identity incomplete for every occurrence.
    assert totals["metadata_complete"] == 1
    assert totals["qualifying"] == 0
    assert totals["literature_candidates"] == 3
    assert totals["not_literature_origin"] == 3
    diagnostics = {(d["kind"], d["locator"]) for d in summary["diagnostics"]}
    assert diagnostics == {
        ("duplicate_id", "lit_1"),
        ("missing_id", "hydrodynamics/calc.yaml#2"),
        ("malformed_list", "misc/broken.yaml"),
        ("nonboolean_use_as_test", "lit_3"),
        ("missing_tolerance", "no_tol"),
    }
    assert summary["source_types"] == {"python": 3, "textbook": 3}


def test_completeness_needs_every_declared_field(tmp_path):
    _write(tmp_path, "structural/a.yaml", {"source_type": "textbook", "worked_examples": [
        COMPLETE,
        {**COMPLETE, "id": "no_units", "output_units": {}},
        {**COMPLETE, "id": "no_version", "source_version": None},
        {**COMPLETE, "id": "no_basis", "tolerance_basis": ""},
        {**COMPLETE, "id": "no_input_units", "input_units": {"other": "m"}},
        {**COMPLETE, "id": "table", "printed_page": None, "source_table": "2-1"},
        {**COMPLETE, "id": "file_level"},
    ]})
    _write(tmp_path, "structural/b.yaml", {
        "source_type": "standard", "source_url": "u", "source_version": "v",
        "worked_examples": [{k: v for k, v in COMPLETE.items()
                             if k not in ("source_url", "source_version")} | {"id": "inherited"}],
    })
    _write(tmp_path, "hydrodynamics/c.yaml", {
        "source_type": "python", "worked_examples": [{**COMPLETE, "id": "synthetic_ok"}],
    })
    summary = audit_mod.audit(tmp_path)
    assert summary["totals"]["metadata_complete"] == 5
    assert summary["metadata_complete_ids"] == [
        "file_level", "inherited", "lit_1", "synthetic_ok", "table",
    ]
    # Complete metadata without literature origin does not qualify.
    assert summary["domains"]["high_priority"]["hydrodynamics"]["qualifying"] == 0
    structural = summary["domains"]["high_priority"]["structural"]
    assert (structural["qualifying"], structural["gap_to_target"]) == (4, 6)
    assert summary["targets"]["total_gap"] == 196


def test_domain_targets_and_gaps(tmp_path):
    _tree(tmp_path)
    summary = audit_mod.audit(tmp_path)
    domains = summary["domains"]
    assert list(domains["high_priority"]) == list(audit_mod.HIGH_PRIORITY)
    assert domains["high_priority"]["structural"]["literature_candidates"] == 3
    assert domains["high_priority"]["structural"]["qualifying"] == 0
    assert domains["high_priority"]["structural"]["gap_to_target"] == 10
    assert domains["high_priority"]["cathodic_protection"]["records"] == 0
    assert domains["other"] == ["(root)", "document_intelligence", "misc"]
    assert summary["targets"] == {"per_high_priority_domain": 10, "total": 200,
                                  "total_gap": 200}
    assert summary["inventories"]["document_intelligence_domains"] == 2
    assert summary["inventories"]["shared_parameters"] == {"total": 2, "with_units": 1}


def test_output_is_deterministic_offline_and_omits_free_text(tmp_path, monkeypatch, capsys):
    _tree(tmp_path)

    def no_network(*args, **kwargs):
        raise AssertionError("network access attempted")

    monkeypatch.setattr(socket.socket, "connect", no_network)
    before = {name for name in sys.modules if name.startswith("digitalmodel")}
    assert audit_mod.main([str(tmp_path)]) == 0
    first = capsys.readouterr().out
    assert audit_mod.main([str(tmp_path)]) == 0
    assert capsys.readouterr().out == first
    assert {name for name in sys.modules if name.startswith("digitalmodel")} == before
    for text in ("SECRET-NOTE", "SECRET-DESCRIPTION", "/private/x.pdf", "example.org"):
        assert text not in first
    json.loads(first)


def test_empty_root_fails(tmp_path, capsys):
    assert audit_mod.main([str(tmp_path)]) == 1
    assert "no YAML" in capsys.readouterr().err


def test_parse_error_names_the_file_and_fails(tmp_path, capsys):
    _tree(tmp_path)
    (tmp_path / "structural" / "bad.yaml").write_text("a: [1,\n", encoding="utf-8")
    assert audit_mod.main([str(tmp_path)]) == 1
    assert "structural/bad.yaml" in capsys.readouterr().err


def test_repository_fixtures_include_the_chapter_5_cases():
    before = {p: p.read_bytes() for p in sorted(FIXTURES.rglob("*.y*ml"))}
    summary = audit_mod.audit(FIXTURES)
    assert {"en400_2020_ch5_ex5_1", "en400_2020_ch5_ex5_2"} <= set(summary["explicit_ids"])
    assert summary["totals"]["records_encountered"] > 2
    assert summary["inventories"]["shared_parameters"]["total"] > 0
    assert {p: p.read_bytes() for p in sorted(FIXTURES.rglob("*.y*ml"))} == before

