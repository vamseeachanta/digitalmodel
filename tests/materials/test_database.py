"""Offline database contracts; strength fixtures remain in test_grade_matrix.py."""
from dataclasses import FrozenInstanceError, replace
import os
from pathlib import Path
import re
import subprocess
from unittest.mock import Mock

import pytest

from digitalmodel import legacy_evidence
from digitalmodel.materials import grades
from digitalmodel.materials import database as database_module
from digitalmodel.materials.database import MaterialDatabase, load_database
from digitalmodel.materials.database_schema import Strengths


@pytest.fixture
def database():
    return load_database()


def test_all_reconciled_grades_are_loaded_once_per_stored_level(database):
    expected = sum(
        (int(g.smts_psl1_mpa is not None) + int(g.smts_mpa is not None))
        if g.standard == "API 5L" else 1
        for g in grades.all_grades()
    )
    assert len(database) == expected
    assert len(set(database)) == len(database)
    for record in database.values():
        assert database[record.key] is record


# Names and product levels are pinned to test_grade_matrix.py's API cases.
@pytest.mark.parametrize(
    "name", ["A25", "A", "X42", "X52", "X65", "X70", "X80", "X90", "X100", "X120"]
)
@pytest.mark.parametrize("psl", ["PSL1", "PSL2", "psl1", "unknown"])
def test_psl_selection_matches_existing_reconciliation(database, name, psl):
    g = grades.get(name)
    if (psl == "unknown"
            or (psl.upper() == "PSL1" and g.smts_psl1_mpa is None)
            or (psl.upper() == "PSL2" and g.smts_mpa is None)):
        for query in (database.lookup, grades.smts_mpa):
            with pytest.raises(ValueError, match="PSL"):
                query(name, psl=psl)
        return
    record = database.lookup(name, psl=psl)
    assert record.strengths.smys_mpa == grades.smys_mpa(name)
    assert record.strengths.smts_mpa == grades.smts_mpa(name, psl=psl)
    assert record.product_level == psl.upper()


@pytest.mark.parametrize(
    "name", ["L360", "l485", "x52", "ah36", "Grade A", "A", "316L", "2205"]
)
def test_aliases_and_distinct_grade_a_are_preserved(database, name):
    level = "PSL1" if grades.get(name).name == "A" else "PSL2"
    assert database.lookup(name, psl=level).designation == grades.get(name).name
    assert database.lookup("A", psl="PSL1").key != database.lookup("Grade A").key


def test_values_and_citations_equal_the_source_records(database):
    for record in database.values():
        source = grades.get(record.designation)
        assert record.specification == source.standard
        assert record.strengths.units == "MPa"
        assert record.strengths.smys_mpa == source.smys_mpa
        assert record.strengths.smts_mpa == grades.smts_mpa(
            source.name, psl=record.product_level or "PSL2"
        )
        citation = source.source_psl1 if record.product_level == "PSL1" else source.source
        assert record.provenance.citation == citation
        assert record.notes == source.notes


def test_provenance_pins_the_repository_source(database):
    digest = database_module.normalised_source_digest(Path(grades.__file__).read_bytes())
    for record in database.values():
        provenance = record.provenance
        assert provenance.repository_path == "src/digitalmodel/materials/grades.py"
        assert provenance.sha256 == digest
        if provenance.repository_revision is not None:
            assert re.fullmatch(r"[a-f0-9]{40}", provenance.repository_revision)
        assert provenance.retrieved_on_utc
        assert provenance.repository_terms == "MIT License"
        assert provenance.original_source_terms == "not re-verified in this job"


# The PR #2741 merge: the revision of the pack's tagged historical locators
# (issue #6120). Historical evidence only; it does not identify the current
# grade source.
_HISTORICAL_LOCATOR_ANCHOR = "b4c10284fa7d28398e6fa02c262c219c0fec8fef"
_UNPINNED_FORBIDDEN_CLAIMS = (
    r"shipped records assign",
    r"\bCurrent revision-\d+ receipt",
    r"\bAssigned source revision\b",
    r"source revision is a main ancestor",
    r"Locators use that revision",
)


def _require_assigned_revision(revision):
    """Report an unpinned revision as pending; on main it is a failure.

    Main is recognised from GitHub's ref (the nightly sweep on main sets
    refs/heads/main) or from DIGITALMODEL_ENFORCE_SOURCE_REVISION=1.
    """
    if revision is not None:
        assert isinstance(revision, str) and re.fullmatch(r"[a-f0-9]{40}", revision), (
            "source revision must be a full Git commit hash"
        )
        return
    reason = ("PENDING: grades.py provenance is digest-only; assignment and "
              "reachability from main are unverified until the merge revision "
              "is pinned (issue #2778)")
    if (os.environ.get("GITHUB_REF") == "refs/heads/main"
            or os.environ.get("DIGITALMODEL_ENFORCE_SOURCE_REVISION") == "1"):
        pytest.fail(reason + "; main requires an assigned revision")
    pytest.skip(reason)


@pytest.mark.parametrize("revision", [
    float("nan"), True, "text", "", 0, -1, 1e308, "a" * 39, "a" * 41,
])
def test_invalid_revision_is_never_treated_as_assigned(revision):
    with pytest.raises(AssertionError, match="revision"):
        _require_assigned_revision(revision)


def test_digest_only_pin_matches_working_tree_source(database):
    """Digest check only: the pinned SHA-256 identifies these source bytes.

    It establishes neither an assigned revision nor reachability from main.
    """
    digest = database_module.normalised_source_digest(Path(grades.__file__).read_bytes())
    assert database_module._SOURCE_SHA256 == digest
    assert all(record.provenance.sha256 == digest for record in database.values())


def test_source_revision_is_assigned_and_reachable_from_main(database):
    """Issue #2778: the source revision must belong to current or archived main.

    Pending (skipped) while the pin is digest-only; enforced on main.
    """
    revision = database_module._SOURCE_REVISION
    assert all(record.provenance.repository_revision == revision
               for record in database.values())
    _require_assigned_revision(revision)
    provenance = database.lookup("X52").provenance
    source = legacy_evidence.read_evidence(
        Path(__file__).resolve().parents[2], revision, provenance.repository_path,
    )
    assert database_module.normalised_source_digest(source) == provenance.sha256


@pytest.fixture
def unpinned_database(monkeypatch):
    monkeypatch.setattr(database_module, "_SOURCE_REVISION", None)
    monkeypatch.delenv("GITHUB_REF", raising=False)
    monkeypatch.delenv("DIGITALMODEL_ENFORCE_SOURCE_REVISION", raising=False)
    return load_database()


def test_unpinned_revision_is_reported_pending_off_main(unpinned_database):
    with pytest.raises(pytest.skip.Exception, match="PENDING"):
        test_source_revision_is_assigned_and_reachable_from_main(unpinned_database)
    with pytest.raises(pytest.skip.Exception, match="PENDING"):
        test_pack_line_citations_resolve_at_assigned_revision(unpinned_database)


@pytest.mark.parametrize("variable, value", [
    ("GITHUB_REF", "refs/heads/main"),
    ("DIGITALMODEL_ENFORCE_SOURCE_REVISION", "1"),
])
def test_unpinned_revision_fails_on_main(
    monkeypatch, unpinned_database, variable, value,
):
    monkeypatch.setenv(variable, value)
    with pytest.raises(pytest.fail.Exception, match="main requires"):
        test_source_revision_is_assigned_and_reachable_from_main(unpinned_database)
    with pytest.raises(pytest.fail.Exception, match="main requires"):
        test_pack_line_citations_resolve_at_assigned_revision(unpinned_database)


def test_unpinned_revision_stays_pending_on_a_pull_request_ref(
    monkeypatch, unpinned_database,
):
    monkeypatch.setenv("GITHUB_REF", "refs/pull/6121/merge")
    with pytest.raises(pytest.skip.Exception, match="PENDING"):
        test_source_revision_is_assigned_and_reachable_from_main(unpinned_database)


@pytest.mark.parametrize("name, smts", [("S275", 410.0), ("S355", 470.0)])
def test_en_10025_record_carries_corrected_tensile_minimum(database, name, smts):
    """Issue #5999: database records project the 3 mm <= t <= 16 mm Rm minima."""
    record = database.lookup(name)
    assert record.strengths.smts_mpa == smts
    assert "3 mm <= t <= 16 mm" in record.provenance.citation


def test_s420_record_does_not_claim_en_10025_2(database):
    """S420's product standard is unresolved; the record keeps the assumed pair."""
    record = database.lookup("S420")
    assert (record.strengths.smys_mpa, record.strengths.smts_mpa) == (420.0, 520.0)
    assert record.specification == "EN 10025-3/-4 (unresolved)"
    assert "10025-2" not in record.specification
    assert "10025-2" not in record.provenance.citation
    assert record.edition is None and record.product_level is None
    assert "assumed" in record.notes.lower()


def test_digest_only_provenance_needs_no_git_history(monkeypatch):
    def unexpected_git(*args, **kwargs):
        pytest.fail("digest-only provenance must not require Git history")

    monkeypatch.setattr(database_module, "_SOURCE_REVISION", None)
    monkeypatch.setattr(subprocess, "run", unexpected_git)
    database = load_database()
    test_provenance_pins_the_repository_source(database)
    test_pinned_revision_matches_source_digest(database)
    assert database.source_digest_matches


def test_pinned_revision_matches_source_digest(database):
    """Digest-only and revision pins must identify the inspected source bytes."""
    provenance = database.lookup("X52").provenance
    if provenance.repository_revision is None:
        source = Path(grades.__file__).read_bytes()
    else:
        source = legacy_evidence.read_evidence(
            Path(__file__).resolve().parents[2],
            provenance.repository_revision, provenance.repository_path,
        )
    assert database_module.normalised_source_digest(source) == provenance.sha256


@pytest.fixture
def configured_revision_database(monkeypatch):
    monkeypatch.setattr(database_module, "_SOURCE_REVISION", "a" * 40)
    database = load_database()
    test_provenance_pins_the_repository_source(database)
    return database


def assert_configured_evidence_read(read):
    read.assert_called_once_with(
        Path(__file__).resolve().parents[2], "a" * 40, "src/digitalmodel/materials/grades.py",
    )


@pytest.mark.parametrize("line_ending", ["\n", "\r\n", "\r"])
def test_configured_revision_accepts_matching_source(
    monkeypatch, configured_revision_database, line_ending,
):
    source = Path(grades.__file__).read_text(encoding="utf-8")
    source = source.replace("\n", line_ending).encode("utf-8")
    read = Mock(return_value=source)
    monkeypatch.setattr(legacy_evidence, "read_evidence", read)
    test_pinned_revision_matches_source_digest(configured_revision_database)
    assert_configured_evidence_read(read)


def test_configured_revision_rejects_altered_source(
    monkeypatch, configured_revision_database,
):
    source = Path(grades.__file__).read_bytes() + b"\n# altered source\n"
    read = Mock(return_value=source)
    monkeypatch.setattr(legacy_evidence, "read_evidence", read)
    with pytest.raises(AssertionError):
        test_pinned_revision_matches_source_digest(configured_revision_database)
    assert_configured_evidence_read(read)


def test_configured_revision_missing_history_fails(
    monkeypatch, configured_revision_database,
):
    error = ValueError("Historical source is unavailable")
    read = Mock(side_effect=error)
    monkeypatch.setattr(legacy_evidence, "read_evidence", read)
    with pytest.raises(ValueError) as caught:
        test_pinned_revision_matches_source_digest(configured_revision_database)
    assert caught.value is error
    assert_configured_evidence_read(read)


@pytest.mark.parametrize("path", [
    "docs/domains/materials/database-gaps.html",
    "src/digitalmodel/materials/docs/agent-pack.md",
])
def test_shipped_docs_match_source_provenance(database, path):
    root = Path(__file__).resolve().parents[2]
    document = (root / path).read_text(encoding="utf-8")
    provenance = database.lookup("X52").provenance
    assert provenance.sha256 in document
    if provenance.repository_revision is None:
        assert "digest-only" in document
        assert "assigned after merge" in document
        # Only the labelled historical locator anchor may appear; no other
        # revision may be presented as the current source pin.
        if _HISTORICAL_LOCATOR_ANCHOR in document:
            assert "historical locators at the PR #2741 merge" in " ".join(document.split())
        assert not re.search(
            r"\b[a-f0-9]{40}\b", document.replace(_HISTORICAL_LOCATOR_ANCHOR, "")
        )
        assert "https://github.com/vamseeachanta/digitalmodel/issues/2778" in document
        # While unpinned, no present-tense claim of an assigned revision.
        flat = " ".join(document.split())
        for claim in _UNPINNED_FORBIDDEN_CLAIMS:
            assert not re.search(claim, flat, re.IGNORECASE), (
                f"{path} claims an assigned revision while unpinned: {claim}"
            )
        if path.endswith("agent-pack.md"):
            assert "legacy_evidence.read_evidence" in document
            assert f"git show {_HISTORICAL_LOCATOR_ANCHOR}" not in document
        # The stored retrieval date must be stated, apart from older dates.
        assert provenance.retrieved_on_utc in document
    else:
        assert provenance.repository_revision in document
        assert "digest-only" not in document
        assert "assigned after merge" not in document


def test_edition_metadata_is_not_inferred(database):
    for record in database.values():
        if record.specification == "API 5L":
            assert record.edition is not None, f"missing edition for {record.key}"
            assert record.edition in record.provenance.citation
        else:
            assert record.edition is None


def test_missing_associations_are_explicitly_null(database):
    # No general grade-to-detail-class mapping is established by grades.py.
    for record in database.values():
        assert record.sn_curve_ids is None
        assert record.standards_registry_id is None
        assert record.structural_shape_id is None


def test_duplicate_keys_are_rejected(database):
    record = database.lookup("X52")
    with pytest.raises(ValueError, match="duplicate material key"):
        MaterialDatabase([record, record])


@pytest.mark.parametrize("field", ["designation", "specification", "edition"])
def test_blank_identity_metadata_is_rejected(database, field):
    with pytest.raises(ValueError, match=field):
        replace(database.lookup("X52"), **{field: " "})


@pytest.mark.parametrize("value", [True, "MPa", float("nan"), float("inf")])
def test_invalid_strength_is_rejected(value):
    g = grades.get("X52")
    with pytest.raises(ValueError, match="smys_mpa.*finite positive"):
        Strengths(smys_mpa=value, smts_mpa=g.smts_mpa)


def test_nonpositive_and_inverted_strengths_are_rejected():
    g = grades.get("X52")
    zero = g.smys_mpa - g.smys_mpa
    with pytest.raises(ValueError, match="smys_mpa.*finite positive"):
        Strengths(smys_mpa=zero, smts_mpa=g.smts_mpa)
    with pytest.raises(ValueError, match="smts_mpa.*smys_mpa"):
        Strengths(smys_mpa=g.smts_mpa, smts_mpa=g.smys_mpa)


def test_units_are_required_and_consistent():
    g = grades.get("X52")
    with pytest.raises(ValueError, match="units.*MPa"):
        Strengths(smys_mpa=g.smys_mpa, smts_mpa=g.smts_mpa, units="psi")


def test_missing_provenance_is_rejected(database):
    with pytest.raises(ValueError, match="provenance"):
        replace(database.lookup("X52"), provenance=None)
    with pytest.raises(ValueError, match="citation"):
        replace(database.lookup("X52").provenance, citation="")


@pytest.mark.parametrize(
    "field,value",
    [("repository_revision", "HEAD"), ("repository_revision", ""),
     ("repository_revision", " "), ("repository_revision", 123),
     ("sha256", "unestablished"),
     ("retrieved_on_utc", "unestablished"), ("repository_path", "../grades.py")],
)
def test_malformed_provenance_is_rejected(database, field, value):
    with pytest.raises(ValueError, match=field):
        replace(database.lookup("X52").provenance, **{field: value})


def test_missing_strengths_are_rejected(database):
    with pytest.raises(ValueError, match="strengths"):
        replace(database.lookup("X52"), strengths=None)


@pytest.mark.parametrize("line_ending", ["\r\n", "\r"])
def test_source_digest_normalises_line_endings(line_ending):
    source = Path(grades.__file__).read_text(encoding="utf-8")
    converted = source.replace("\n", line_ending).encode("utf-8")
    assert database_module.normalised_source_digest(converted) == (
        database_module.normalised_source_digest(source.encode("utf-8"))
    )


def test_source_digest_detects_changed_text():
    source = Path(grades.__file__).read_text(encoding="utf-8")
    changed = source.replace("MaterialGrade", "materialGrade", 1)
    assert changed != source
    assert database_module.normalised_source_digest(changed.encode("utf-8")) != (
        database_module.normalised_source_digest(source.encode("utf-8"))
    )


def test_source_drift_does_not_block_loading(monkeypatch, database):
    changed_digest = database_module._SOURCE_SHA256[::-1]
    monkeypatch.setattr(database_module, "_SOURCE_SHA256", changed_digest)
    drifted = load_database()
    assert set(drifted) == set(database)
    assert drifted.source_digest_matches is False


def test_source_drift_requires_refreshed_provenance():
    assert load_database().source_digest_matches, (
        "the grade module's text changed since the pinned digest was recorded: "
        "inspect the change, then refresh the pinned revision, digest and date "
        "in the database module"
    )


def test_distinct_editions_cannot_silently_overwrite_grade_lookup(database):
    record = database.lookup("X52")
    other = replace(record, edition=None)
    assert record.key != other.key
    with pytest.raises(ValueError, match="ambiguous grade lookup"):
        MaterialDatabase([record, other])


def test_invalid_product_level_is_rejected(database):
    with pytest.raises(ValueError, match="product_level"):
        replace(database.lookup("X52"), product_level=None)
    with pytest.raises(ValueError, match="product_level"):
        replace(database.lookup("S355"), product_level="PSL1")


@pytest.mark.parametrize("field", ["sn_curve_ids", "standards_registry_id", "structural_shape_id"])
def test_unestablished_foreign_keys_are_rejected(database, field):
    value = ("unestablished:curve:air",) if field == "sn_curve_ids" else "unestablished"
    with pytest.raises(ValueError, match=field):
        MaterialDatabase([replace(database.lookup("X52"), **{field: value})])


def test_record_and_database_cannot_be_mutated(database):
    record = database.lookup("X52")
    with pytest.raises(FrozenInstanceError):
        record.designation = "changed"
    with pytest.raises(TypeError):
        database[record.key] = record
    with pytest.raises(AttributeError):
        database.source_digest_matches = False


def test_unknown_stable_key_and_grade_are_rejected(database):
    with pytest.raises(KeyError):
        database["unestablished"]
    with pytest.raises(KeyError):
        database.lookup("ZZ999")


def test_key_lookup_does_not_reenter_grade_reconciliation(database, monkeypatch):
    record = database.lookup("X52")

    def forbidden(*args, **kwargs):
        raise AssertionError("stable-key lookup must use the index")

    monkeypatch.setattr(grades, "get", forbidden)
    monkeypatch.setattr(grades, "all_grades", forbidden)
    assert database[record.key] is record


# Pack locators: [path:Lx-Ly] resolves at the assigned revision, and
# [path@<hash>:Lx-Ly] is a historical locator at the PR #2741 merge, kept
# as evidence for findings that have since changed (issue #6120).
_PACK_CITATION = re.compile(r"\[([^\]\s@]+)(?:@([a-f0-9]{40}))?:L(\d+)-L(\d+)\]")


def _pack_citations():
    root = Path(__file__).resolve().parents[2]
    pack = (root / "src/digitalmodel/materials/docs/agent-pack.md").read_text(
        encoding="utf-8"
    )
    citations = _PACK_CITATION.findall(pack)
    assert citations, "the pack must retain its source locators"
    # Every bracketed L-range must parse; none may escape the pattern above.
    assert len(citations) == len(re.findall(r":L\d+-L\d+\]", pack))
    return root, citations


def _assert_citations_resolve(root, revision, citations):
    """Every locator must name a nonempty range in the given Git tree.

    Expected bounds come from Git's source text, independently of the loader.
    This checks resolution; engineering meaning still requires document review.
    """
    sources = {}
    for path, first, last in citations:
        if path not in sources:
            sources[path] = legacy_evidence.read_evidence(
                root, revision, path,
            ).decode("utf-8").splitlines()
        # One-based, inclusive source locators, as specified in the pack header.
        assert 1 <= int(first) <= int(last) <= len(sources[path]), path
        assert any(line.strip() for line in sources[path][int(first) - 1:int(last)])


def test_pack_line_citations_resolve_at_assigned_revision(database):
    """Issue #6120: untagged locators resolve at the assigned revision."""
    revision = database.lookup("X52").provenance.repository_revision
    _require_assigned_revision(revision)
    root, citations = _pack_citations()
    _assert_citations_resolve(
        root, revision, [(p, a, b) for p, tag, a, b in citations if not tag])


def test_pack_historical_citations_resolve_at_the_pr_2741_merge():
    """Issue #6120: tagged locators name only the PR #2741 merge and resolve there."""
    root, citations = _pack_citations()
    historical = [(p, a, b) for p, tag, a, b in citations if tag]
    assert historical, "fixed defects keep their historical evidence"
    assert {tag for _, tag, _, _ in citations if tag} == {_HISTORICAL_LOCATOR_ANCHOR}
    _assert_citations_resolve(root, _HISTORICAL_LOCATOR_ANCHOR, historical)


# Spot checks that re-anchored locators name the symbol their pack row cites,
# read from Git at the assigned revision (issue #6120).
@pytest.mark.parametrize("path, first, last, needle", [
    ("src/digitalmodel/materials/grades.py", 195, 242, "def _en(name: str)"),
    ("src/digitalmodel/materials/grades.py", 132, 148, "def _duplex("),
    ("src/digitalmodel/materials/grades.py", 262, 299, "def get(name: str)"),
    ("src/digitalmodel/materials/grades.py", 446, 500,
     "def legacy_pipeline_material_library_mpa("),
    ("src/digitalmodel/materials/line_pipe.py", 412, 463, "def line_pipe("),
    ("src/digitalmodel/materials/line_pipe.py", 356, 364, "def available_schedules("),
    ("src/digitalmodel/materials/line_pipe.py", 186, 266, "def __post_init__("),
    ("src/digitalmodel/materials/line_pipe.py", 262, 266,
     'if self.grade.standard != "API 5L":'),
    ("docs/registry/implementation-map.yaml", 24416, 24422,
     "- id: api-5ct-5l-grade-tables"),
    ("tests/materials/test_grade_matrix.py", 25, 67,
     "def test_api_5l_published_values("),
])
def test_reanchored_locator_names_its_symbol(database, path, first, last, needle):
    revision = database.lookup("X52").provenance.repository_revision
    _require_assigned_revision(revision)
    root, citations = _pack_citations()
    assert (path, "", str(first), str(last)) in citations
    text = legacy_evidence.read_evidence(root, revision, path).decode("utf-8")
    assert needle in "\n".join(text.splitlines()[first - 1:last])


def test_materials_ci_checkout_includes_pinned_history():
    """Issue #2778: the existing materials domain gate needs complete history."""
    import yaml

    root = Path(__file__).resolve().parents[2]
    workflow = yaml.safe_load(
        (root / ".github/workflows/quality-gates-by-domain.yml").read_text(
            encoding="utf-8"
        )
    )
    steps = workflow["jobs"]["domain-tests"]["steps"]
    checkout, = (step for step in steps
                 if step.get("uses", "").startswith("actions/checkout@"))
    # The existing domain workflow uses zero to retain history for citations;
    # this is a workflow contract, not an engineering limit.
    assert checkout["with"]["fetch-depth"] == 0


@pytest.mark.parametrize("path", [
    "docs/domains/materials/database-gaps.html",
    "src/digitalmodel/materials/database_schema.py",
])
def test_shape_link_docs_name_both_candidate_catalogues(path):
    # Issue #1204 plan review: the merged steel_shapes.py interface ships a
    # synthetic, tests-only sample; data/aisc_shapes.yaml is a second catalogue.
    # Neither is linkable yet, and the choice between them is open.
    root = Path(__file__).resolve().parents[2]
    document = (root / path).read_text(encoding="utf-8")
    assert "steel_shapes.py" in document
    assert "data/aisc_shapes.yaml" in document
    assert "synthetic" in document
