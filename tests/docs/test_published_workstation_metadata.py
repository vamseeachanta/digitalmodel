# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Published documentation describes compute capacity without internal aliases."""

import importlib.util
import json
import os
import re
import socket
import sys
from pathlib import Path

import pytest

from scripts.capabilities import build_cfd_runtime_estimator as estimator
from scripts.capabilities import build_sloshing_cfd_showcase as study
from scripts.cfd import run_sloshing_3d_benchmark as benchmark


ROOT = Path(__file__).resolve().parents[2]
# Assemble aliases so the regression check does not publish them verbatim.
INTERNAL_HOSTS = (
    "-".join(("dev", "secondary")),
    "-".join(("a", "l", "2")),
    "-".join(("dev", "primary")),
    "-".join(("gpu", "claw")),
)
PUBLISHED_SUFFIXES = (".html", ".htm", ".md", ".json", ".yaml", ".yml")
DOCUMENTATION_HOSTS = INTERNAL_HOSTS + tuple("-".join(parts) for parts in (
    ("ace", "linux", "1"), ("ace", "linux", "2"),
    ("a", "l", "1"), ("dev", "gpu"),
))
ISSUE_DOCUMENTATION = (
    "examples/blender/cube-render/README.md",
    "examples/reporting/calculix-beam-validation-wrk-1341.yaml",
    "examples/reporting/calculix-beam-validation-wrk-1341.html",
    "docs/plans/2026-05-05-issue-285-gis-skill-cross-application.md",
    "docs/plans/2026-05-05-issue-464-capytaine-bem-module.md",
    "docs/plans/2026-05-05-issue-470-openfoam-seakeeping.md",
    "docs/api/cfd/cfd-runtime-estimator.html",
    "docs/api/cfd/sloshing-cfd-study.html",
    "docs/api/cfd/sloshing-compute.json",
    "docs/api/cfd/sloshing-3d-benchmark.json",
)


# Intentional historical exceptions, each recorded individually (issue 3197).
# The OpenFOAM baseline report keeps its published filename because
# docs/audits/module-report-evidence.json pins the report by path and content
# hash. The exemption is narrow (review round 2): the path is exempt only for
# the pinned file itself, and in text only the whole filename is exempt, never
# the bare alias, a name with a prefix or suffix, or a copy in another folder.
HISTORICAL_EXCEPTIONS = (
    "openfoam-baseline-" + INTERNAL_HOSTS[2] + ".html",
)
HISTORICAL_FOLDER = ROOT / "docs/reports/2026-10-09-compute-program"
HISTORICAL_PATHS = frozenset(HISTORICAL_FOLDER / name for name in HISTORICAL_EXCEPTIONS)
# A whole filename: not joined to a name character before or after it. A dot
# may follow only as punctuation (end of sentence, ellipsis), never as the start
# of a further extension such as ".bak", ".md" or ".2027-01-02" (review s1).
HISTORICAL_NAME_PATTERNS = tuple(
    re.compile(r"(?<![a-z0-9_.-])" + re.escape(name) + r"(?![a-z0-9_-]|\.[a-z0-9_])")
    for name in HISTORICAL_EXCEPTIONS
)

# One alias kept in one file (issue 3197): the page's SHA-256 in
# docs/audits/knowledge-pack-acceptance.json is current, and editing the page
# would make that recorded acceptance evidence stale. Only this alias, only in
# this exact file, is exempt.
ALIAS_EXCEPTIONS = {
    "docs/cad-inventory/ecosystem-and-automation-surface.md": DOCUMENTATION_HOSTS[4],
}
ALIAS_EXCEPTION_PATHS = {(ROOT / path).resolve(): alias for path, alias in ALIAS_EXCEPTIONS.items()}


def assert_no_internal_host(root: Path, aliases=INTERNAL_HOSTS) -> None:
    candidates = [root] if root.is_file() else root.rglob("*")
    base = root.parent if root.is_file() else root
    pages = sorted(path for path in candidates
                   if path.is_file() and path.suffix.lower() in PUBLISHED_SUFFIXES)
    assert pages, "No published documentation was scanned"
    offenders = []
    for path in pages:
        relative = path.relative_to(base).as_posix()
        text = path.read_text(encoding="utf-8", errors="replace").casefold()
        for name, pattern in zip(HISTORICAL_EXCEPTIONS, HISTORICAL_NAME_PATTERNS):
            # The substring test skips the regex on the ~1 GB of pages that
            # never mention the name; the regex alone took ~30 s on docs/.
            if name in text:
                text = pattern.sub(" ", text)
        searched = text
        if path.resolve() not in HISTORICAL_PATHS:
            searched = relative.casefold() + "\n" + text
        exempt = ALIAS_EXCEPTION_PATHS.get(path.resolve())
        if any(alias in searched for alias in aliases if alias != exempt):
            offenders.append(relative)
    assert offenders == [], f"Internal workstation alias in: {offenders}"


@pytest.mark.parametrize("suffix", PUBLISHED_SUFFIXES)
@pytest.mark.parametrize("uppercase", (False, True))
@pytest.mark.parametrize("alias", INTERNAL_HOSTS, ids=("retired", "shared", "primary", "gpu"))
def test_scan_rejects_a_planted_alias(tmp_path, suffix, uppercase, alias):
    page = tmp_path / "nested" / f"study{suffix}"
    page.parent.mkdir()
    alias = alias.upper() if uppercase else alias
    page.write_text(f"<p>{alias}</p>", encoding="utf-8")
    with pytest.raises(AssertionError, match="nested/study"):
        assert_no_internal_host(tmp_path)


@pytest.mark.parametrize("alias", INTERNAL_HOSTS, ids=("retired", "shared", "primary", "gpu"))
@pytest.mark.parametrize("uppercase", (False, True))
def test_scan_rejects_an_alias_in_a_published_filename(tmp_path, alias, uppercase):
    alias = alias.upper() if uppercase else alias
    (tmp_path / f"{alias}.json").write_text("{}", encoding="utf-8")
    with pytest.raises(AssertionError, match="Internal workstation alias"):
        assert_no_internal_host(tmp_path)


def test_scan_accepts_workstation_capacity(tmp_path):
    (tmp_path / "study.html").write_text("a 32-core workstation", encoding="utf-8")
    assert_no_internal_host(tmp_path)


@pytest.mark.parametrize("alias", INTERNAL_HOSTS, ids=("retired", "shared", "primary", "gpu"))
def test_scan_rejects_an_alias_in_legacy_encoded_documentation(tmp_path, alias):
    (tmp_path / "legacy.md").write_bytes(b"\xb1 " + alias.encode("ascii"))
    with pytest.raises(AssertionError, match="legacy.md"):
        assert_no_internal_host(tmp_path)


def test_scan_rejects_an_empty_census(tmp_path):
    with pytest.raises(AssertionError, match="No published documentation"):
        assert_no_internal_host(tmp_path)


def require_listed_file(path: Path) -> Path:
    assert path.is_file(), f"Expected a file at {path}"
    return path


@pytest.mark.parametrize("relative", ISSUE_DOCUMENTATION)
def test_issue_documentation_file_exists(relative):
    require_listed_file(ROOT / relative)


def test_issue_documentation_census_is_complete():
    assert len(ISSUE_DOCUMENTATION) == len(set(ISSUE_DOCUMENTATION)) == 10


@pytest.mark.parametrize("relative", ISSUE_DOCUMENTATION)
def test_issue_documentation_has_no_internal_host(relative):
    assert_no_internal_host(require_listed_file(ROOT / relative), DOCUMENTATION_HOSTS)


def test_listed_file_rejects_a_directory(tmp_path):
    path = tmp_path / ISSUE_DOCUMENTATION[0]
    path.mkdir(parents=True)
    (path / "nested.md").write_text("Compute capacity", encoding="utf-8")
    with pytest.raises(AssertionError, match="Expected a file") as error:
        require_listed_file(path)
    assert str(path) in str(error.value)


@pytest.mark.parametrize("case", (str.lower, str.upper, str.capitalize),
                         ids=("lowercase", "uppercase", "mixed-case"))
@pytest.mark.parametrize("alias", DOCUMENTATION_HOSTS,
                         ids=tuple(f"alias-{i}" for i in range(len(DOCUMENTATION_HOSTS))))
def test_scan_rejects_an_alias_in_a_single_document(tmp_path, alias, case):
    page = tmp_path / "study.md"
    page.write_text(f"Compute: {case(alias)}", encoding="utf-8")
    with pytest.raises(AssertionError, match=r"study\.md"):
        assert_no_internal_host(page, DOCUMENTATION_HOSTS)


def test_scan_accepts_a_single_document_with_workstation_roles(tmp_path):
    page = tmp_path / "study.md"
    page.write_text("Dedicated CFD workstation; general-purpose workstation", encoding="utf-8")
    assert_no_internal_host(page, DOCUMENTATION_HOSTS)


def test_scan_rejects_a_missing_document(tmp_path):
    with pytest.raises(AssertionError, match="No published documentation was scanned"):
        assert_no_internal_host(tmp_path / "missing.md", DOCUMENTATION_HOSTS)


def test_published_documentation_has_no_internal_host():
    docs = ROOT / "docs"
    assert (docs / "api/cfd/sloshing-cfd-study.html").is_file()
    assert (docs / "api/cfd/cfd-runtime-estimator.html").is_file()
    # Issue 3197: every documentation file is checked for the full alias set.
    assert_no_internal_host(docs, DOCUMENTATION_HOSTS)


def test_rendered_examples_have_no_internal_host():
    assert_no_internal_host(ROOT / "examples", DOCUMENTATION_HOSTS)


@pytest.mark.parametrize("folder", ("docs/plans/2026", "examples/reporting/old"))
@pytest.mark.parametrize("alias", DOCUMENTATION_HOSTS,
                         ids=tuple(f"alias-{i}" for i in range(len(DOCUMENTATION_HOSTS))))
def test_full_alias_guard_rejects_a_new_historical_occurrence(tmp_path, folder, alias):
    page = tmp_path / folder / "notes.md"
    page.parent.mkdir(parents=True)
    page.write_text(f"Tests pass on {alias.upper()}.", encoding="utf-8")
    with pytest.raises(AssertionError, match="notes.md"):
        assert_no_internal_host(tmp_path, DOCUMENTATION_HOSTS)


def test_alias_exception_covers_only_its_file_and_alias(tmp_path):
    relative, alias = next(iter(ALIAS_EXCEPTIONS.items()))
    page = ROOT / relative
    assert page.is_file() and alias in page.read_text(encoding="utf-8").casefold()
    audit = (ROOT / "docs/audits/knowledge-pack-acceptance.json").read_text(encoding="utf-8")
    assert f'"{relative}": "' in audit
    assert_no_internal_host(page, DOCUMENTATION_HOSTS)
    other = next(a for a in DOCUMENTATION_HOSTS if a != alias)
    copy = tmp_path / "copy.md"
    copy.write_text(page.read_text(encoding="utf-8"), encoding="utf-8")
    with pytest.raises(AssertionError, match="copy.md"):
        assert_no_internal_host(copy, DOCUMENTATION_HOSTS)
    copy.write_text(f"{alias} {other}", encoding="utf-8")
    with pytest.raises(AssertionError, match="copy.md"):
        assert_no_internal_host(copy, DOCUMENTATION_HOSTS)


def test_historical_exception_covers_only_the_exact_report_filename(tmp_path):
    exception = HISTORICAL_EXCEPTIONS[0]
    page = tmp_path / "README.md"
    page.write_text(f"| `{exception}` | baseline |", encoding="utf-8")
    assert_no_internal_host(tmp_path)
    page.write_text(f"`{exception}` was run on {INTERNAL_HOSTS[2]}", encoding="utf-8")
    with pytest.raises(AssertionError, match="README.md"):
        assert_no_internal_host(tmp_path)
    (tmp_path / "README.md").unlink()
    (tmp_path / exception.replace(".html", "-v2.html")).write_text("x", encoding="utf-8")
    with pytest.raises(AssertionError, match="v2.html"):
        assert_no_internal_host(tmp_path)


@pytest.mark.parametrize("relative, body", (
    ("docs/reports/2027-01-02/rerun-{name}", "<p>baseline rerun</p>"),
    ("docs/reports/copy/{name}", "<p>copy</p>"),
    ("docs/reports/2026-10-09-compute-program/{name}", "<p>copy</p>"),
    ("docs/README.md", "see the 2027-{name} page"),
    ("docs/README.md", "see the {name}x page"),
    ("docs/README.md", "see {name_upper}_old"),
    ("docs/README.md", "see the {name}.bak file"),
    ("docs/README.md", "see {name}.sha256"),
    ("docs/README.md", "[x]({name}.md)"),
    ("docs/README.md", "{name}.2027-01-02"),
), ids=("prefixed-filename", "copy-in-other-folder", "same-folder-outside-repo",
        "prefixed-name-in-text", "suffixed-name-in-text", "upper-case-suffixed-name",
        "second-extension-bak", "second-extension-sha256", "second-extension-link",
        "dated-suffix"))
def test_historical_exception_rejects_a_prefixed_name_or_a_copy(tmp_path, relative, body):
    name = HISTORICAL_EXCEPTIONS[0]
    page = tmp_path / relative.format(name=name)
    page.parent.mkdir(parents=True, exist_ok=True)
    page.write_text(body.format(name=name, name_upper=name.upper()), encoding="utf-8")
    with pytest.raises(AssertionError, match="Internal workstation alias"):
        assert_no_internal_host(tmp_path)


@pytest.mark.parametrize("text", (
    "/{name}", "`{name}`", '("{name}", "title")', "{name}", "{name}.", "{upper}",
    "see {name}...", "{name}#top", "{name}?v=2",
), ids=("after-slash", "backticks", "call-argument", "whole-file", "end-of-sentence",
        "upper-case", "ellipsis", "anchor", "query"))
def test_historical_exception_accepts_the_whole_filename(tmp_path, text):
    name = HISTORICAL_EXCEPTIONS[0]
    (tmp_path / "README.md").write_text(text.format(name=name, upper=name.upper()),
                                        encoding="utf-8")
    assert_no_internal_host(tmp_path)


def test_historical_exception_accepts_the_pinned_report_itself():
    for path in HISTORICAL_PATHS:
        assert_no_internal_host(path)


def test_historical_exception_is_the_pinned_report():
    exception = HISTORICAL_EXCEPTIONS[0]
    assert (ROOT / "docs/reports/2026-10-09-compute-program" / exception).is_file()
    audit = (ROOT / "docs/audits/module-report-evidence.json").read_text(encoding="utf-8")
    assert f"docs/reports/2026-10-09-compute-program/{exception}" in audit


def test_study_renders_capacity_instead_of_input_host():
    compute = json.loads((ROOT / "docs/api/cfd/sloshing-compute.json").read_text(encoding="utf-8"))
    compute["machine"]["host"] = INTERNAL_HOSTS[0]
    section = study._compute_section(compute)
    assert not any(alias in section for alias in INTERNAL_HOSTS)
    assert "on a 32-core workstation (" in section
    assert compute["machine"]["solver"] in section


@pytest.mark.parametrize("cores, expected", [(32, "32-core workstation"), (None, "workstation")])
def test_estimator_does_not_embed_input_host(tmp_path, monkeypatch, cores, expected):
    compute = json.loads((ROOT / "docs/api/cfd/sloshing-compute.json").read_text(encoding="utf-8"))
    compute["machine"]["host"] = INTERNAL_HOSTS[0]
    if cores is None:
        compute["machine"].pop("cores")
    else:
        compute["machine"]["cores"] = cores
    (tmp_path / "sloshing-compute.json").write_text(json.dumps(compute), encoding="utf-8")
    monkeypatch.setattr(estimator, "_REPO", tmp_path)
    monkeypatch.setattr(estimator, "_CFD", tmp_path)
    monkeypatch.setattr(estimator, "_OUT", tmp_path / "estimator.html")
    estimator.main()
    page = (tmp_path / "estimator.html").read_text(encoding="utf-8")
    assert not any(alias in page for alias in INTERNAL_HOSTS)
    data = json.loads(page.split("const DATA = ", 1)[1].split(";", 1)[0])
    assert data["machine"]["host"] == expected
    assert compute["machine"]["host"] == INTERNAL_HOSTS[0]


@pytest.mark.parametrize("label", [None, "parallel"])
@pytest.mark.parametrize("cores, expected", [(8, "8-core workstation"), (None, "workstation")])
def test_benchmark_collect_publishes_capacity(tmp_path, monkeypatch, label, cores, expected):
    monkeypatch.setattr(benchmark, "_REPO", tmp_path)
    monkeypatch.setattr(benchmark, "_MANIFEST", tmp_path / "benchmark.json")
    monkeypatch.setattr(os, "cpu_count", lambda: cores)
    monkeypatch.setattr(os, "uname", lambda: pytest.fail("Metadata must not query a hostname"),
                        raising=False)
    monkeypatch.setattr(socket, "gethostname", lambda: INTERNAL_HOSTS[-1])
    manifest = benchmark.collect(60, 0.3, [], label=label)
    suffix = label or (f"{cores}-core-workstation" if cores else "workstation")
    assert Path(manifest["_out_path"]).name == f"benchmark-{suffix}.json"
    assert INTERNAL_HOSTS[-1] not in manifest["_out_path"]
    saved = json.loads((tmp_path / manifest["_out_path"]).read_text(encoding="utf-8"))
    assert saved["meta"]["box"] == expected
    assert saved["meta"]["cores"] == cores
    assert "hostname" not in saved["meta"]


def test_benchmark_refresh_matches_dedicated_dispatch_manifest(tmp_path, monkeypatch):
    spec = importlib.util.spec_from_file_location(
        "refresh_dispatch", ROOT / "scripts/setup/dispatch-cfd-run.py")
    dispatch = importlib.util.module_from_spec(spec)
    monkeypatch.setitem(sys.modules, spec.name, dispatch)
    spec.loader.exec_module(dispatch)
    monkeypatch.setattr(dispatch, "REPO_ROOT", tmp_path)
    monkeypatch.setattr(benchmark, "_REPO", tmp_path)
    monkeypatch.setattr(benchmark, "_MANIFEST",
                        tmp_path / "docs/api/cfd/sloshing-3d-benchmark.json")
    monkeypatch.setattr(os, "cpu_count", lambda: 8)
    monkeypatch.setattr(socket, "gethostname", lambda: INTERNAL_HOSTS[-1])
    manifest = benchmark.collect(60, 0.3, [])
    host = next(host for host in dispatch.default_hosts() if host.dedicated)
    assert tmp_path / manifest["_out_path"] == host.manifest


def test_benchmark_refresh_does_not_supply_a_hostname_label():
    script = (ROOT / "scripts/setup/verify-cfd-box.sh").read_text(encoding="utf-8")
    refresh = script.split('if [[ "${1:-}" == "--benchmark" ]]; then', 1)[1]
    assert "hostname" not in refresh
    assert "--label" not in refresh


@pytest.mark.parametrize("relative", [
    "scripts/setup/README-cfd-box.md",
    "scripts/setup/dispatch-cfd-run.py",
    "scripts/setup/verify-cfd-box.sh",
])
def test_setup_publication_files_have_no_internal_aliases(relative):
    path = require_listed_file(ROOT / relative)
    text = path.read_text(encoding="utf-8").casefold()
    assert not any(alias in text for alias in DOCUMENTATION_HOSTS), relative


def test_published_benchmark_uses_capacity_filename():
    path = ROOT / "docs/api/cfd/sloshing-3d-benchmark-8-core-workstation.json"
    manifest = json.loads(path.read_text(encoding="utf-8"))
    assert manifest["meta"]["box"] == "8-core workstation"
    assert manifest["meta"]["cores"] == 8
    assert "hostname" not in manifest["meta"]


# Issue 3197: the four parametric library builders and their atlas manifests.
PARAMETRIC_BUILDERS = (
    "build_diffraction_library",
    "build_drilling_riser_drift_off_library",
    "build_drilling_riser_envelope_library",
    "build_orcaflex_library",
)
LIBRARY_ATLASES = (
    "diffraction_library",
    "drilling_riser_drift_off",
    "drilling_riser_envelope",
    "orcaflex_library",
)


@pytest.mark.parametrize("name", PARAMETRIC_BUILDERS)
def test_parametric_builder_source_has_no_internal_alias(name):
    path = require_listed_file(ROOT / "scripts/parametric" / f"{name}.py")
    text = path.read_text(encoding="utf-8").casefold()
    assert not any(alias in text for alias in DOCUMENTATION_HOSTS), name


@pytest.mark.parametrize("name", PARAMETRIC_BUILDERS)
def test_parametric_builder_regenerates_manifest_without_alias(tmp_path, monkeypatch, name):
    spec = importlib.util.spec_from_file_location(
        f"builder_3197_{name}", ROOT / "scripts/parametric" / f"{name}.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    monkeypatch.setattr(module, "REPO_ROOT", tmp_path)
    module.main()
    manifests = sorted((tmp_path / "atlases").rglob("manifest.yaml"))
    assert len(manifests) == 1
    assert_no_internal_host(manifests[0], DOCUMENTATION_HOSTS)
    # The committed atlas is the one the builder regenerates.
    basename = manifests[0].parents[1].name
    committed = ROOT / "atlases" / basename
    atlas_id = manifests[0].parent.name
    assert (committed / "default.txt").read_text(encoding="utf-8").strip() == atlas_id
    assert (committed / atlas_id / "manifest.yaml").read_text(encoding="utf-8") == \
        manifests[0].read_text(encoding="utf-8")


@pytest.mark.parametrize("basename", LIBRARY_ATLASES)
def test_committed_library_atlas_has_no_internal_alias(basename):
    assert_no_internal_host(ROOT / "atlases" / basename, DOCUMENTATION_HOSTS)


def test_library_atlas_scan_rejects_a_planted_alias(tmp_path):
    manifest = tmp_path / "orcaflex_library" / "abc" / "manifest.yaml"
    manifest.parent.mkdir(parents=True)
    manifest.write_text(f"note: run on {DOCUMENTATION_HOSTS[0]}\n", encoding="utf-8")
    with pytest.raises(AssertionError, match="manifest.yaml"):
        assert_no_internal_host(tmp_path / "orcaflex_library", DOCUMENTATION_HOSTS)
