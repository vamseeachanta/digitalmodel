"""Selector, verdict and OWNERS.toml helpers of the advisory fast gate (shadow)."""

from copy import deepcopy
import json
from pathlib import Path
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/ci"))

import detect_touched_domains as detector  # noqa: E402
import fast_gate  # noqa: E402
import generate_owners  # noqa: E402

# Spelled in two parts: fast_gate.named_tests treats a test file that holds a
# file name as a reader of that file, which would hide the gap tested here.
HELPER = "tests/engine_test_support" ".py"

FIXTURES = Path(__file__).parent / "fixtures" / "fast_gate"
OWNERS = fast_gate.load_owners((FIXTURES / "OWNERS.toml").read_text(encoding="utf-8"))
CASES = json.loads((FIXTURES / "selection_cases.json").read_text(encoding="utf-8"))["cases"]
DOMAINS = [
    detector.Domain("citations", ("tests/citations/",)),
    detector.Domain("contracts", ("tests/docs/",)),
    detector.Domain("marine-engineering", ("tests/marine_ops/fowt/",)),
    detector.Domain("subsea", ("tests/subsea/",)),
]


@pytest.mark.parametrize("case", CASES, ids=[case["id"] for case in CASES])
def test_changed_paths_select_the_expected_test_files(case, tmp_path):
    # tmp_path holds no files: a test path outside OWNERS.toml reads as deleted.
    result = fast_gate.select(case["changed"], OWNERS, DOMAINS, root=tmp_path)
    assert result["selected"] == case["selected"]
    assert result["shards"] == case["shards"]
    assert result["fallback"] == case["fallback"]
    if "extras" in case:
        assert result["extras"] == case["extras"]
    assert sorted(result["reasons"]) == sorted(case["changed"]), "every changed path has a reason"


def test_new_test_file_outside_owners_falls_back_to_its_domain(tmp_path):
    new = tmp_path / "tests/subsea/test_new.py"
    new.parent.mkdir(parents=True)
    new.write_text("def test_new(): pass\n")
    result = fast_gate.select(["tests/subsea/test_new.py"], OWNERS, DOMAINS, root=tmp_path)
    assert result["selected"] == ["tests/subsea/riser/test_joint.py", "tests/subsea/test_catenary.py"]
    assert result["fallback"] == {"tests/subsea/test_new.py": ["subsea"]}


def test_package_documents_follow_the_detector(monkeypatch, tmp_path):
    monkeypatch.setattr(detector, "package_document_domains",
                        lambda path, domains: {"contracts"} if "/docs/" in path else None)
    result = fast_gate.select(["src/digitalmodel/citations/docs/agent-pack.md"], OWNERS, DOMAINS, root=tmp_path)
    assert result["selected"] == ["tests/docs/test_routing.py"]


def test_shard_needs_follow_the_selection(tmp_path):
    result = fast_gate.select(["uv.lock"], OWNERS, DOMAINS, root=tmp_path)
    assert result["node"] is False  # only the source-locator test needs the formatter
    assert result["gmsh"] is False
    assert fast_gate.needs({"tests/docs/test_source_locators.py"}, OWNERS)["node"] is True
    assert fast_gate.select(["README.md"], OWNERS, DOMAINS, root=tmp_path)["node"] is False


def test_unsupported_owners_version_is_rejected():
    with pytest.raises(ValueError):
        fast_gate.load_owners("version = 2\n")


@pytest.mark.parametrize("code,count,verdict", [
    (None, 0, "pass"), (0, 3, "pass"), (5, 3, "pass"), (1, 3, "fail"), (2, 3, "fail"), (None, 3, "fail"),
])
def test_fast_verdict(code, count, verdict):
    assert fast_gate.verdict_of(code, count) == verdict


@pytest.mark.parametrize("result,has_domains,verdict", [
    ("success", "true", "pass"), ("failure", "true", "fail"), ("skipped", "false", "pass"),
    ("skipped", "true", "unknown"), ("cancelled", "true", "unknown"), ("", "", "unknown"),
])
def test_matrix_verdict(result, has_domains, verdict):
    assert fast_gate.matrix_verdict(result, has_domains) == verdict


@pytest.mark.parametrize("fast,matrix,agree", [
    ("pass", "pass", True), ("fail", "fail", True), ("pass", "fail", False), ("fail", "pass", False),
    ("unknown", "pass", None), ("not-run", "fail", None),
])
def test_agreement(fast, matrix, agree):
    assert fast_gate.agreement(fast, matrix) == {"pair": f"{fast}/{matrix}", "agree": agree}


def test_agree_writes_both_verdicts_for_the_head(tmp_path):
    selection = tmp_path / "selection.json"
    selection.write_text(json.dumps({"base": "b" * 40, "changed": ["src/digitalmodel/units.py"],
                                     "selected": ["tests/subsea/test_catenary.py"], "shards": ["subsea"],
                                     "fallback": {}, "owners_current": True}))
    result = tmp_path / "result.json"
    result.write_text(json.dumps({"verdict": "fail", "shards": ["subsea"], "duration_seconds": 12.5,
                                  "exit_code": 1, "junit": {"tests": 4, "failures": 1, "errors": 0, "skipped": 0}}))
    out, summary = tmp_path / "out/shadow.json", tmp_path / "summary.md"
    code = fast_gate.main([
        "agree", "--selection", str(selection), "--result", str(result), "--event", "pull_request",
        "--pull-request", "7", "--head-sha", "a" * 40, "--run-id", "11", "--run-attempt", "1",
        "--fast-result", "success", "--matrix-result", "failure", "--has-domains", "true",
        "--matrix", json.dumps({"include": [{"domain": "subsea", "runner": "ubuntu-latest"}]}),
        "--out", str(out), "--summary", str(summary),
    ])
    assert code == 0
    record = json.loads(out.read_text())
    assert record["head_sha"] == "a" * 40
    assert record["fast_gate"]["verdict"] == "fail"
    assert record["domain_matrix"] == {"job_result": "failure", "verdict": "fail", "shards": ["subsea"]}
    assert (record["pair"], record["agree"]) == ("fail/fail", True)
    assert "fail/fail" in summary.read_text()


def test_agree_without_a_fast_result_is_not_comparable(tmp_path):
    out = tmp_path / "shadow.json"
    fast_gate.main(["agree", "--result", str(tmp_path / "missing.json"), "--event", "pull_request",
                    "--matrix-result", "success", "--has-domains", "true", "--out", str(out)])
    record = json.loads(out.read_text())
    assert (record["pair"], record["agree"]) == ("unknown/pass", None)


def test_agree_on_a_push_records_no_fast_verdict(tmp_path):
    out = tmp_path / "shadow.json"
    fast_gate.main(["agree", "--event", "push", "--matrix-result", "success", "--has-domains", "true",
                    "--out", str(out)])
    assert json.loads(out.read_text())["agree"] is None


def test_run_with_nothing_selected_passes_without_pytest(tmp_path):
    selection = tmp_path / "selection.json"
    selection.write_text(json.dumps({"selected": [], "shards": []}))
    out = tmp_path / "result.json"
    assert fast_gate.main(["run", "--selection", str(selection), "--junit", str(tmp_path / "j.xml"),
                           "--out", str(out)]) == 0
    record = json.loads(out.read_text())
    assert (record["verdict"], record["exit_code"], record["selected_count"]) == ("pass", None, 0)


@pytest.mark.parametrize("path,unit", [
    ("src/digitalmodel/units.py", "src/digitalmodel/units.py"),
    ("src/digitalmodel/subsea/__init__.py", "src/digitalmodel/subsea/"),
    ("src/digitalmodel/subsea/catenary.py", "src/digitalmodel/subsea/"),
    ("src/digitalmodel/subsea/riser/joint.py", "src/digitalmodel/subsea/riser/"),
    ("src/digitalmodel/subsea/riser/legacy/a.py", "src/digitalmodel/subsea/riser/"),
    ("scripts/ci/fast_gate.py", None),
])
def test_unit_of(path, unit):
    assert generate_owners.unit_of(path) == unit


def test_folder_compression_round_trips():
    universe = {"tests/a/test_1.py", "tests/a/test_2.py", "tests/a/b/test_3.py", "tests/c/test_4.py"}
    for chosen in ({"tests/a/test_1.py"}, {"tests/a/test_1.py", "tests/a/test_2.py", "tests/a/b/test_3.py"},
                   universe, {"tests/a/b/test_3.py", "tests/c/test_4.py"}):
        entries = generate_owners.compress(chosen, universe)
        assert generate_owners.expand(entries, universe) == chosen
    assert generate_owners.compress(universe - {"tests/a/test_2.py"}, universe) == [
        "tests/a/b/", "tests/a/test_1.py", "tests/c/"]


def test_gate_extras():
    assert generate_owners.gate_extras(
        "uv run --no-sources --with-editable '.[test,fowt]' python -m pytest tests/x/") == ["fowt", "test"]
    assert generate_owners.gate_extras("uv run --extra test --extra cfd python -m pytest") == ["cfd", "test"]


def test_load_only_leaves_out_imports_inside_functions(tmp_path):
    source = tmp_path / "engine.py"
    source.write_text("import digitalmodel.units\n"
                      "try:\n    import digitalmodel.optional\nexcept ImportError:\n    pass\n"
                      "def run():\n    import digitalmodel.fatigue\n"
                      "class Router:\n    def route(self):\n        from digitalmodel import subsea\n")
    every, _ = generate_owners.imported_names(source, "digitalmodel")
    loaded, _ = generate_owners.imported_names(source, "digitalmodel", load_only=True)
    assert {"digitalmodel.units", "digitalmodel.optional", "digitalmodel.fatigue",
            "digitalmodel.subsea"} <= every
    assert loaded == {"digitalmodel.units", "digitalmodel.optional"}


def test_imports_resolve_relative_and_string_references(tmp_path):
    package = tmp_path / "src/digitalmodel"
    (package / "subsea/riser").mkdir(parents=True)
    for name in ("__init__.py", "units.py", "subsea/__init__.py", "subsea/riser/__init__.py",
                 "subsea/riser/joint.py"):
        (package / name).write_text("")
    (package / "subsea/catenary.py").write_text("from .riser import joint\nfrom ..units import METRE\n")
    modules = generate_owners.module_files(tmp_path)
    names, _ = generate_owners.imported_names(package / "subsea/catenary.py", "digitalmodel.subsea")
    resolved = {generate_owners.resolve(name, modules) for name in names}
    assert {"digitalmodel.subsea.riser.joint", "digitalmodel.units"} <= resolved
    found = generate_owners.string_references(
        {"python -m digitalmodel.subsea.catenary", "src/digitalmodel/subsea/riser/data/table.yml"},
        modules, tmp_path)
    assert found == {"digitalmodel.subsea.catenary", "unit:src/digitalmodel/subsea/riser/"}


# ------------------------------------------------ pull request gate (--pr) --
# Owner decision, 17 Dec 2026: PR checks finish in 2 to 3 minutes.


def test_pr_new_test_file_selects_only_itself(tmp_path):
    new = tmp_path / "tests/subsea/test_new.py"
    new.parent.mkdir(parents=True)
    new.write_text("def test_new(): pass\n")
    result = fast_gate.select(["tests/subsea/test_new.py"], OWNERS, DOMAINS, root=tmp_path, pr=True)
    assert result["selected"] == ["tests/subsea/test_new.py"]
    assert result["fallback"] == {}


def test_pr_shared_files_leave_whole_domains_to_the_nightly_run(tmp_path):
    result = fast_gate.select(["uv.lock"], OWNERS, DOMAINS, root=tmp_path, pr=True)
    assert result["selected"] == []
    assert "nightly" in result["reasons"]["uv.lock"]


def test_pr_trim_defers_slow_unchanged_files_and_adds_smoke(tmp_path):
    smoke = tmp_path / "tests/subsea/test_catenary.py"
    smoke.parent.mkdir(parents=True)
    smoke.write_text("def test_smoke(): pass\n")
    result = {"selected": ["tests/subsea/riser/test_joint.py", "tests/docs/test_routing.py"]}
    durations = {"tests/subsea/riser/test_joint.py": 60.0, "tests/docs/test_routing.py": 60.0}
    trimmed = fast_gate.trim_for_pr(result, ["tests/docs/test_routing.py"], OWNERS, durations,
                                    ["tests/subsea/test_catenary.py"], 5.0, root=tmp_path)
    # The changed slow file stays; the unchanged slow one waits for the nightly run.
    assert trimmed["selected"] == ["tests/docs/test_routing.py", "tests/subsea/test_catenary.py"]
    assert trimmed["deferred_slow"] == ["tests/subsea/riser/test_joint.py"]


def test_test_lists_name_existing_files():
    for name in ("smoke_tests.txt", "ci_harness_tests.txt", "repo_contract_tests.txt", "serial_tests.txt"):
        paths = fast_gate.read_list(ROOT / "scripts/ci" / name)
        assert paths and len(paths) == len(set(paths)), name
        for path in paths:
            assert (ROOT / path).is_file(), f"{name}: {path}"


def test_history_is_fetched_only_for_tests_that_read_earlier_commits(tmp_path):
    (tmp_path / "test_plain.py").write_text("def test_plain(): pass\n")
    (tmp_path / "test_cited.py").write_text("from digitalmodel.legacy_evidence import read_evidence\n")
    assert fast_gate.needs_history(["test_plain.py", "test_gone.py"], tmp_path) is False
    assert fast_gate.needs_history(["test_plain.py", "test_cited.py"], tmp_path) is True
    assert fast_gate.needs_history(["test_cited.py::test_case"], tmp_path) is True


def test_history_is_not_fetched_for_a_reader_named_only_in_text(tmp_path):
    # #5509: a comment, docstring, string or test name that mentions a reader
    # reads no history; matching the text fetched it for every CI harness change.
    (tmp_path / "test_text.py").write_text(
        '"""legacy_evidence reads blobs."""\n'
        "# historical_provenance is not imported here\n"
        "def test_legacy_evidence_defaults():\n"
        "    assert 'check_reviewed_revision'\n")
    assert fast_gate.needs_history(["test_text.py"], tmp_path) is False
    for real in ("tests/workflows/test_ci_triggers.py", "tests/workflows/test_ci_image.py",
                 "tests/workflows/test_pr_checkout_overlap.py",
                 "tests/scripts/test_detect_touched_domains.py",
                 "tests/cathodic_protection/test_evidence_application.py"):
        assert fast_gate.needs_history([real], ROOT) is False, real


@pytest.mark.parametrize("source", [
    "import digitalmodel.legacy_evidence\n",
    "from digitalmodel import legacy_evidence as e\n",
    "def test_x():\n    from digitalmodel.parametric import historical_provenance\n",
    "def test_x(history):\n    history.legacy_evidence.publication_digest(1)\n",
    "def test_x(module):\n    module.kit.check_reviewed_revision(1, 2)\n",
    "this is not python: legacy_evidence (\n",
])
def test_history_is_fetched_for_every_code_use_of_a_reader(tmp_path, source):
    (tmp_path / "test_use.py").write_text(source)
    assert fast_gate.needs_history(["test_use.py"], tmp_path) is True


def test_history_is_fetched_for_the_provenance_retention_tests(tmp_path):
    # #5682: test_historical_provenance_retention.py reads retained blobs through
    # historical_provenance and does not name legacy_evidence.
    (tmp_path / "test_retained.py").write_text(
        "from digitalmodel.parametric import historical_provenance as history\n")
    assert fast_gate.needs_history(["test_retained.py"], tmp_path) is True
    real = "tests/parametric/test_historical_provenance_retention.py"
    assert fast_gate.needs_history([real], ROOT) is True


def test_history_is_fetched_for_pinned_newsletter_replay():
    # The replay subprocess reads original hull and sloshing inputs by blob ID.
    assert fast_gate.needs_history(["tests/report_evals/test_report_evals.py"], ROOT)


def test_history_is_fetched_for_the_module_report_revision_check():
    # #5933: the fatigue module report test reads its reviewed revision, an older
    # commit of main, through module_report_kit.check_reviewed_revision.
    real = "tests/reporting/test_fatigue_module_report.py"
    assert fast_gate.needs_history([real], ROOT) is True


def test_history_is_fetched_for_the_duplicate_inventory_commit_scan():
    # #7637: Table 2 of DUPLICATE_SETS.md is compared with a scan of the commit it
    # names, an older commit of main, through inventory_at_commit.
    real = "tests/solvers/orcaflex/test_duplicate_sets_doc_7600.py"
    assert fast_gate.needs_history([real], ROOT) is True


@pytest.mark.parametrize("changed", [
    ["docs/domains/subsea/notes.md"],
    ["docs/domains/subsea/notes.md", "docs/img/plot.png", "data/new_table.csv"],
    ["data/aisc_shapes.yaml"],
    ["docs/guides/operator-guide.md"],
    ["docs/registry/module-routing.yaml"],
    ["docs/maps/digitalmodel-operator-map.md"],
    ["docs/domains/subsea/build.py"],
    ["docs/domains/subsea/notes.md", "src/digitalmodel/units.py"],
    ["README.md"],
    [],
])
def test_pr_trim_keeps_smoke_for_every_kind_of_change(changed):
    selected = fast_gate.select(changed, OWNERS, DOMAINS, pr=True)
    smoke = fast_gate.read_list(ROOT / "scripts/ci/smoke_tests.txt")
    trimmed = fast_gate.trim_for_pr(selected, changed, OWNERS, {}, smoke, 5.0)
    assert set(trimmed["selected"]) == set(selected["selected"]) | set(smoke)


def test_run_deselects_slow_tests_and_limits_each_test(tmp_path, monkeypatch):
    calls = []

    class Done:
        returncode = 0

    monkeypatch.setattr(fast_gate.subprocess, "run", lambda command, **kw: calls.append(command) or Done())
    selection = tmp_path / "selection.json"
    selection.write_text(json.dumps({"selected": ["tests/test_a.py"], "shards": []}))
    assert fast_gate.main(["run", "--selection", str(selection), "--junit", str(tmp_path / "j.xml"),
                           "--out", str(tmp_path / "r.json")]) == 0
    command = calls[0]
    assert command[len(command) - 1 - command[::-1].index("-m") + 1] == "not slow"
    assert "--timeout=60" in command


def test_slow_list_names_tests_by_node_id():
    for line in fast_gate.read_list(ROOT / "scripts/ci/slow_tests.txt"):
        path = line.split("::", 1)[0]
        assert "::" in line and (ROOT / path).is_file(), line


@pytest.fixture(scope="module")
def selector_inputs():
    """Parse the fixed checkout once per worker. Diffs and outputs stay per case."""
    owners = fast_gate.load_owners((ROOT / "tests/OWNERS.toml").read_text(encoding="utf-8"))
    return owners, frozenset(fast_gate.atlas_basis())


@pytest.fixture
def select_for(monkeypatch, tmp_path, selector_inputs):
    owners, basis = selector_inputs
    monkeypatch.setattr(fast_gate, "read_owners", lambda root, changed: (deepcopy(owners), True))
    monkeypatch.setattr(fast_gate, "atlas_basis", lambda: set(basis))

    def run(changed, *options):
        monkeypatch.setattr(fast_gate, "changed_files", lambda base, head: changed)
        out = tmp_path / "selection.json"
        args = ["select", "--pr", "--base", "b", "--head", "h", "--out", str(out), *options]
        assert fast_gate.main(args) == 0
        return json.loads(out.read_text(encoding="utf-8"))

    return run


def test_every_pull_request_runs_the_smoke_set_and_the_contracts(select_for):
    result = select_for(["README.md"])
    expected = [path for name in ("smoke_tests.txt", "repo_contract_tests.txt")
                for path in fast_gate.read_list(ROOT / "scripts/ci" / name)]
    assert result["selected"] == sorted(expected)


@pytest.mark.parametrize("path", [
    "docs/reports/modules/new_report/manifest.json",
    "docs/audits/analytical-riser-regression.json",
])
def test_report_pin_selects_the_squash_check_with_main_history(select_for, path):
    node = "tests/reporting/test_module_report_revisions_on_main.py::test_report_revisions_survive_squash"
    selection = select_for([path])
    assert node in selection["selected"]
    assert fast_gate.needs_history([node])


@pytest.mark.parametrize("changed, test", [
    ("src/digitalmodel/lifting_lug/code_checks.py", "tests/docs/test_screening_agent_packs.py"),
    ("src/digitalmodel/orcaflex/viv_screening.py", "tests/docs/test_hydrodynamics_coverage_audit.py"),
    ("tests/marine_ops/installation/test_go_no_go.py", "tests/docs/test_hydrodynamics_coverage_audit.py"),
])
def test_a_change_runs_the_documents_that_record_it(select_for, changed, test):
    """A knowledge pack and a coverage table record names, lines and test counts of
    files they do not import. Without this, the drift showed only on main."""
    assert test in select_for([changed])["selected"]


@pytest.mark.parametrize("changed", [
    "src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/fpso_full_workflow.py",  # #5345
    "examples/workflows/fpso-mooring-full/input.yml",
    "docs/registry/workflows.yaml",
    "docs/registry/workflows/added.yaml",
    "src/digitalmodel/workflow_registry.py",
    "src/digitalmodel/parametric/refresh.py",
    "atlases/fpso_mooring_full/default.txt",
    "atlases/esp_pump_hydraulics/31e26d883763/manifest.yaml",  # #5377: a new atlas (#5385)
])
def test_an_atlas_basis_change_runs_the_atlas_tests_past_the_usual_limit(select_for, tmp_path, changed):
    """#5345 changed a basis file without a rebuild. The gate left the registry test to the
    nightly run as slow (10 s), so the stale atlas showed only on main."""
    recorded = tmp_path / "durations.json"
    recorded.write_text(json.dumps({path: 10.0 for path in fast_gate.ATLAS_TESTS}))
    result = select_for([changed], "--durations", str(recorded))
    assert set(fast_gate.ATLAS_TESTS) <= set(result["selected"])
    assert "atlas basis" in result["reasons"][changed]
    assert "tests/parametric/test_atlas_provenance_entries.py" in result["selected"]


def test_the_atlas_basis_is_the_one_the_fingerprint_hashes():
    from digitalmodel.parametric import refresh

    basis = fast_gate.atlas_basis()
    for workflow in refresh.parametric_workflow_ids():
        row = refresh._row(workflow)
        assert {row["input"], *refresh.SOURCE_FILES.get(row["basename"], [])} <= basis, workflow
    assert all((ROOT / path).is_file() for path in basis)
    # An excused module runs in a response but cannot change a value (#5452): not hashed.
    assert "src/digitalmodel/citations/resolver.py" in refresh.EXCUSED_SOURCE_FILES
    assert "src/digitalmodel/citations/resolver.py" not in basis


@pytest.mark.parametrize("changed, browser", [
    ("tests/report_pack/test_report_pack.py", "true"), ("README.md", "false")])
def test_the_browser_opens_first_only_for_the_report_tests(select_for, monkeypatch, tmp_path, changed, browser):
    outputs = tmp_path / "outputs"
    monkeypatch.setenv("GITHUB_OUTPUT", str(outputs))
    select_for([changed])
    assert f"browser={browser}" in outputs.read_text(encoding="utf-8").splitlines()


def test_a_ci_change_runs_the_harness_tests_past_the_usual_limit(select_for, tmp_path):
    durations = {"tests/workflows/test_ci_triggers.py": 31.0, "tests/docs/test_implementation_map.py": 60.0}
    recorded = tmp_path / "durations.json"
    recorded.write_text(json.dumps(durations))
    selected = select_for([".github/workflows/pr-fast.yml"],
                          "--durations", str(recorded))["selected"]
    assert "tests/workflows/test_ci_triggers.py" in selected  # 31 s: over 5, under 45
    assert "tests/docs/test_implementation_map.py" not in selected


GROUP_OWNERS = {"shards": {
    "subsea": {"tests": ["tests/a.py", "tests/both.py", "tests/watch.py"], "extras": ["test"]},
    "solver-smoke": {"tests": ["tests/cfd.py"], "extras": ["cfd", "test"]},
    "marine": {"tests": ["tests/both.py"], "extras": ["fowt", "test"]},
}}


def test_groups_follow_the_extras_of_the_nightly_shards():
    selected = ["tests/a.py", "tests/both.py", "tests/cfd.py", "tests/new.py", "tests/watch.py"]
    assert fast_gate.run_groups(selected, GROUP_OWNERS, ["tests/watch.py"]) == [
        {"extras": ["test"], "serial": False, "tests": ["tests/a.py", "tests/new.py"]},
        {"extras": ["test"], "serial": True, "tests": ["tests/watch.py"]},
        {"extras": ["cfd", "test"], "serial": False, "tests": ["tests/cfd.py"]},
        {"extras": ["fowt", "test"], "serial": False, "tests": ["tests/both.py"]},
    ]


def test_group_commands_install_the_extras_and_keep_files_together():
    tests = [f"tests/cfd_{i}.py" for i in range(fast_gate.SERIAL_MAX_FILES + 1)]
    group = {"extras": ["cfd", "test"], "serial": False, "tests": tests}
    command = fast_gate.pytest_command(group, Path("junit.xml"), "logical", "pkg @ git+url")
    assert command[:10] == ["uv", "run", "--no-sources", "--extra", "cfd", "--extra", "test",
                            "--with", "pkg @ git+url", "python"]
    assert command[-4:] == ["-n", "logical", "--dist", "loadfile"]
    # No .pytest_cache writes from agents sharing a checkout.
    assert command[command.index("no:cacheprovider") - 1] == "-p"
    alone = fast_gate.pytest_command({**group, "serial": True}, Path("junit.xml"), "logical", "")
    assert alone[0] == sys.executable and "-n" not in alone
    # A small group runs in one process: worker start-up costs more than it saves.
    small = {**group, "tests": tests[:fast_gate.SERIAL_MAX_FILES]}
    assert "-n" not in fast_gate.pytest_command(small, Path("junit.xml"), "logical", "")


@pytest.mark.parametrize("codes,verdict", [
    ([0, 0], "pass"), ([0, 5], "pass"), ([0, 1], "fail"), ([1, 0], "fail"), ([5, 2], "fail"),
])
def test_one_failed_group_fails_the_gate(monkeypatch, tmp_path, codes, verdict):
    groups = [{"extras": ["test"], "serial": False, "tests": ["tests/a.py"]},
              {"extras": ["test"], "serial": True, "tests": ["tests/watch.py"]}]
    selection = tmp_path / "selection.json"
    selection.write_text(json.dumps({"selected": ["tests/a.py", "tests/watch.py"], "shards": ["subsea"],
                                     "groups": groups}))
    left = iter(codes)
    monkeypatch.setattr(fast_gate.subprocess, "run",
                        lambda *args, **kwargs: type("Done", (), {"returncode": next(left)}))
    out = tmp_path / "result.json"
    code = fast_gate.main(["run", "--enforce", "--selection", str(selection),
                           "--junit", str(tmp_path / "junit.xml"), "--out", str(out)])
    record = json.loads(out.read_text())
    assert (record["verdict"], code) == (verdict, 0 if verdict == "pass" else 1)
    assert [run["exit_code"] for run in record["runs"]] == codes


def test_groups_that_lose_a_selected_file_are_rejected(tmp_path):
    selection = tmp_path / "selection.json"
    selection.write_text(json.dumps({"selected": ["tests/a.py", "tests/b.py"], "shards": [],
                                     "groups": [{"extras": ["test"], "serial": False, "tests": ["tests/a.py"]}]}))
    with pytest.raises(ValueError, match="every selected test file"):
        fast_gate.main(["run", "--selection", str(selection), "--junit", str(tmp_path / "j.xml"),
                        "--out", str(tmp_path / "result.json")])


@pytest.mark.parametrize("path", ["docs/domains/subsea/{}.md", "data/{}.csv"])
def test_unreferenced_documents_and_data_keep_smoke_and_contracts(select_for, tmp_path, path):
    result = select_for([path.format(tmp_path.name)])
    contracts = fast_gate.read_list(ROOT / "scripts/ci/repo_contract_tests.txt")
    smoke = fast_gate.read_list(ROOT / "scripts/ci/smoke_tests.txt")
    assert result["selected"] == sorted(set(contracts + smoke))
    assert result["whole"] == sorted(contracts)
    assert result["skip_tests"] is False


def test_registry_cases_run_together_in_isolation_from_other_files():
    registry = "tests/workflows/test_durable_workflows.py"
    watch = "tests/asset_integrity/test_pipeline_defect_screen.py"
    groups = fast_gate.run_groups([watch, registry, "tests/a.py"], GROUP_OWNERS, [watch, registry])
    assert [g["tests"] for g in groups] == [["tests/a.py"], [watch], [registry]]
    assert [g["serial"] for g in groups] == [False, True, True]
    commands = [fast_gate.pytest_command(g, Path("j.xml"), "4", "", markers="not slow", timeout=60)
                for g in groups]
    assert all("-n" not in cmd for cmd in commands[:2])
    assert commands[2][-4:] == ["-n", "4", "--dist", "worksteal"]
    assert "not slow" in commands[2] and "--timeout=60" in commands[2]
    assert "-n" not in fast_gate.pytest_command(groups[2], Path("j.xml"), "", "")


def _named_repo(tmp_path):
    """A repository whose tests read a demo, a data table and a pinned report by path."""
    import subprocess
    files = {
        "examples/demos/lift/crane_demo.py": "FACTOR = 1.3\n",
        "docs/cases/case-table.json": "{}\n",
        "src/digitalmodel/spectra.py": "X = 1\n",
        "docs/reports/seakeeping/manifest.json": '{"sources": {"src/digitalmodel/spectra.py": "ab"}}\n',
        "tests/test_demo.py": 'DEMO = ROOT / "examples" / "demos" / "lift" / "crane_demo.py"\n',
        "tests/test_cases.py": 'TABLE = CAMPAIGN / "case-table.json"\n',
        "tests/test_report.py": 'REPORT = ROOT / "docs/reports/seakeeping"\n',
        **{f"tests/test_readme_{i}.py": "README = 'README.md'\n" for i in range(fast_gate.NAMED_MAX + 1)},
    }
    for name, text in files.items():
        (tmp_path / name).parent.mkdir(parents=True, exist_ok=True)
        (tmp_path / name).write_text(text)
    subprocess.run(["git", "init", "-q"], cwd=tmp_path, check=True)
    subprocess.run(["git", "add", "-A"], cwd=tmp_path, check=True)
    return tmp_path


def test_pr_selects_tests_that_read_a_changed_file_by_path(tmp_path):
    """#5109: a demo loaded by path, a case table and a digest-pinned source escaped the gate."""
    root = _named_repo(tmp_path)
    changed = ["examples/demos/lift/crane_demo.py", "docs/cases/case-table.json",
               "src/digitalmodel/spectra.py", "examples/README.md", "changelog.d/1-x.md"]
    assert fast_gate.named_tests(changed, root) == {
        "docs/cases/case-table.json": ["tests/test_cases.py"],
        "examples/demos/lift/crane_demo.py": ["tests/test_demo.py"],
        "src/digitalmodel/spectra.py": ["tests/test_report.py"],
    }  # README.md: more than NAMED_MAX test files name it, so it selects none
    assert fast_gate.named_tests(changed, tmp_path / "missing") == {}


def test_scoped_search_keeps_nested_suffix_tests_and_rejects_git_errors(tmp_path):
    import subprocess
    root = _named_repo(tmp_path)
    name = "tests/nested/crane_test.py"
    (root / name).parent.mkdir()
    (root / name).write_text('SOURCE = "crane_demo.py"\n', encoding="utf-8")
    subprocess.run(["git", "add", name], cwd=root, check=True)
    demo = "examples/demos/lift/crane_demo.py"
    assert fast_gate.named_tests([demo], root)[demo] == [name, "tests/test_demo.py"]
    with pytest.raises(subprocess.CalledProcessError):
        fast_gate.named_tests([demo], root.parent)


def test_pr_contracts_run_with_their_slow_tests(select_for):
    result = select_for(["README.md"])
    contracts = sorted(fast_gate.read_list(ROOT / "scripts/ci/repo_contract_tests.txt"))
    assert result["whole"] == contracts
    whole = [group for group in result["groups"] if group.get("whole")]
    assert sorted(path for group in whole for path in group["tests"]) == contracts
    for group in result["groups"]:
        command = fast_gate.pytest_command(group, Path("j.xml"), "", "", markers=fast_gate.PR_MARKERS)
        assert (fast_gate.PR_MARKERS in command) is not bool(group.get("whole"))


def test_contracts_share_workers_without_splitting_serial_groups():
    tests = fast_gate.read_list(ROOT / "scripts/ci/repo_contract_tests.txt")
    group = {"extras": ["test"], "serial": False, "whole": True, "tests": tests}
    cmd = fast_gate.pytest_command(group, Path("j.xml"), "4", "", markers=fast_gate.PR_MARKERS)
    assert cmd[-5:] == ["-n", "4", "--dist", "load", "--maxschedchunk=1"]
    assert fast_gate.PR_MARKERS not in cmd
    serial = fast_gate.pytest_command({**group, "serial": True}, Path("j.xml"), "4", "")
    assert "-n" not in serial


def test_a_data_file_a_manifest_pins_is_not_skipped(select_for, monkeypatch):
    """No code names the file, but a manifest pins it, so its tests run (Codex review on #5298)."""
    monkeypatch.setattr(fast_gate, "named_tests", lambda changed: {
        "data/study/raw/force.dat": ["tests/scripts/test_fast_gate.py"]})
    result = select_for(["data/study/raw/force.dat"])
    assert result["skip_tests"] is False
    assert "tests/scripts/test_fast_gate.py" in result["selected"]


def test_a_data_file_a_record_pins_is_not_skipped(select_for, monkeypatch):
    """No test names the file, but the riser register pins it, so its check nodes run
    (Codex review on #5487, PRO-154)."""
    monkeypatch.setattr(fast_gate, "named_tests", lambda changed: {})
    monkeypatch.setattr(fast_gate, "pinned_nodes", lambda changed: {
        "nodes": list(fast_gate.REGISTER_NODES),
        "reasons": {"data/vessels/raw/floating__rao.json": "pinned by a committed record: 2 check nodes"}})
    result = select_for(["data/vessels/raw/floating__rao.json"])
    assert result["skip_tests"] is False
    assert set(fast_gate.REGISTER_NODES) <= set(result["workflow_nodes"])


@pytest.mark.integration
def test_budget_defers_only_exact_cases_and_nightly_runs_them(tmp_path, monkeypatch):
    import xml.etree.ElementTree as ET
    from scripts.ci import measure_test_budget as test_budget

    (tmp_path / "pytest.ini").write_text("[pytest]\nmarkers = security\n", encoding="utf-8")
    module = tmp_path / "test_cases.py"
    module.write_text("""import pytest
@pytest.mark.parametrize('key', ['a', 'aa'])
def test_one(key):
    assert key
def test_one_more():
    pass
@pytest.mark.security
def test_security():
    pass
""", encoding="utf-8")
    marker = tmp_path / "slow.txt"
    sample = tmp_path / "sample.xml"
    sample.write_text("""<testsuite>
        <testcase classname="test_cases" name="test_one[a]" time="2.123"/>
        <testcase classname="test_cases" name="test_one[aa]" time="2"/>
        <testcase classname="test_cases" name="test_security" time="25"/>
    </testsuite>""", encoding="utf-8")
    test_budget.main([str(sample), "--out", str(marker)])
    summary = tmp_path / "summary.md"
    monkeypatch.setenv("GITHUB_STEP_SUMMARY", str(summary))
    selection = tmp_path / "selection.json"
    selection.write_text(json.dumps({"selected": [str(module)], "shards": []}), encoding="utf-8")
    junit = tmp_path / "results.xml"
    args = ["run", "--enforce", "--selection", str(selection), "--junit", str(junit),
            "--out", str(tmp_path / "result.json"), "--budget-marker", str(marker)]
    assert fast_gate.main(args) == 0
    assert {case.get("name") for case in ET.parse(junit).iter("testcase")} == {
        "test_one[aa]", "test_one_more", "test_security"}
    note = summary.read_text(encoding="utf-8")
    assert "test_cases.py::test_one[a] (unit 2.123 s > 2 s)" in note
    assert "test_security" not in note
    # A run without the PR marker filter keeps every case, including the deferred one.
    assert fast_gate.main([*args, "--markers", ""]) == 0
    assert len(list(ET.parse(junit).iter("testcase"))) == 4
    assert summary.read_text(encoding="utf-8") == note


@pytest.mark.parametrize("group", [{"nodes": True}, {"whole": True}])
def test_budget_never_filters_explicit_nodes_or_contracts(tmp_path, monkeypatch, group):
    calls = []
    monkeypatch.setattr(fast_gate.subprocess, "run",
                        lambda command, **kw: calls.append(command) or fast_gate.subprocess.CompletedProcess(command, 0))
    marker = tmp_path / "slow.txt"
    marker.write_text("# unit 3 s > 2 s\ntests/test_a.py::test_run\n", encoding="utf-8")
    tests = ["tests/test_a.py::test_run" if group.get("nodes") else "tests/test_a.py"]
    selection = tmp_path / "selection.json"
    selection.write_text(json.dumps({"selected": tests, "shards": [],
                                     "groups": [dict(group, tests=tests, extras=["test"], serial=False)]}), encoding="utf-8")
    assert fast_gate.main(["run", "--selection", str(selection), "--junit", str(tmp_path / "j.xml"),
                           "--out", str(tmp_path / "r.json"), "--budget-marker", str(marker)]) == 0
    assert "--budget-marker" not in calls[0]


def test_pr_keeps_module_readers_and_audits_within_the_same_domain(tmp_path, monkeypatch):
    package = tmp_path / "src/digitalmodel/subsea"
    package.mkdir(parents=True)
    for filename, code in {
        "__init__.py": "", "joint.py": "LENGTH = 2",
        "other.py": "HEIGHT = 3\ndef width():\n    from .unread import WIDTH\n    return WIDTH",
        "adapter.py": "from .joint import LENGTH", "unread.py": "WIDTH = 4",
        "bridge.py": "def length():\n    from .adapter import LENGTH\n    return LENGTH",
    }.items():
        (package / filename).write_text(code)
    files = {
        "tests/subsea/test_joint.py": "from digitalmodel.subsea.joint import LENGTH",
        "tests/subsea/test_bridge.py": "from digitalmodel.subsea.bridge import length",
        "tests/subsea/test_other.py": "from digitalmodel.subsea.other import HEIGHT",
        "tests/marine/test_adapter.py": "from digitalmodel.subsea import adapter",
        "tests/subsea/test_indirect.py": "from tests.helpers import LENGTH",
        "tests/marine/local/test_fixture.py": "def test_fixture(): pass",
        "tests/audit/test_paths.py": 'REVIEWED = "src/digitalmodel/subsea/other.py"',
        "tests/extra/test_other.py": "from digitalmodel.subsea import other",
    }
    for name, code in files.items():
        path = tmp_path / name
        path.parent.mkdir(exist_ok=True, parents=True)
        path.write_text(code)
    (tmp_path / "tests/helpers.py").write_text("from digitalmodel.subsea.joint import LENGTH")
    (tmp_path / "tests/marine/local/conftest.py").write_text("from digitalmodel.subsea import joint")
    shards = {name: ([f for f in files if f.startswith(f"tests/{name}/")], ["test"])
              for name in ("subsea", "marine", "extra", "audit")}
    monkeypatch.setattr(generate_owners, "shard_tests", lambda root: shards)
    joint = "src/digitalmodel/subsea/joint.py"
    other = "src/digitalmodel/subsea/other.py"
    unknown = "src/digitalmodel/subsea/new.py"
    init = "src/digitalmodel/subsea/__init__.py"
    unread = "src/digitalmodel/subsea/unread.py"
    changed = ["README.md", "./" + joint, other, unknown, init, unread]
    owners, _ = fast_gate.read_owners(tmp_path, changed)
    result = fast_gate.select([joint], owners, [], tmp_path, pr=True)
    assert result["shards"] == ["audit", "marine", "subsea"]
    assert result["selected"] == [
        "tests/audit/test_paths.py",
        "tests/marine/local/test_fixture.py",
        "tests/marine/test_adapter.py",
        "tests/subsea/test_bridge.py",
        "tests/subsea/test_indirect.py",
        "tests/subsea/test_joint.py",
    ]
    assert fast_gate.select([other], owners, [], tmp_path, pr=True)["shards"] == ["audit", "extra", "subsea"]
    for test in ("tests/subsea/test_other.py", "tests/extra/test_other.py"):
        assert fast_gate.select([joint, test], owners, [], tmp_path, pr=True)["selected"] == sorted(
            [*result["selected"], test])
    for changed in ([joint, other], [unknown], [init], [unread]):
        assert fast_gate.select(changed, owners, [], tmp_path, pr=True)["selected"] == sorted(files)
    assert fast_gate.select([joint], owners, [], tmp_path)["selected"] == sorted(files)


def test_pr_keeps_function_local_readers_alongside_direct_readers(tmp_path, monkeypatch):
    package = tmp_path / "src/digitalmodel/subsea"
    package.mkdir(parents=True)
    joint = package / "joint.py"
    joint.write_text("VALUE = 2\n")
    (package / "adapter.py").write_text(
        "def value():\n    from .joint import VALUE\n    return VALUE\n"
    )
    tests = tmp_path / "tests/subsea"
    tests.mkdir(parents=True)
    (tests / "test_joint.py").write_text(
        "from digitalmodel.subsea.joint import VALUE\n\ndef test_joint():\n    assert VALUE == 2\n"
    )
    (tests / "test_adapter.py").write_text(
        "from digitalmodel.subsea.adapter import value\n\ndef test_adapter():\n    assert value() == 2\n"
    )
    files = ["tests/subsea/test_adapter.py", "tests/subsea/test_joint.py"]
    monkeypatch.setattr(generate_owners, "shard_tests", lambda root: {"subsea": (files, ["test"])})

    joint.write_text("VALUE = 3\n")
    changed = [joint.relative_to(tmp_path).as_posix()]
    owners, _ = fast_gate.read_owners(tmp_path, changed)
    assert fast_gate.select(changed, owners, [], tmp_path, pr=True)["selected"] == files


def test_longest_groups_and_files_start_first_without_splitting_nodes():
    selected = ["tests/new.py", "tests/a.py", "tests/watch.py", "tests/cfd.py",
                "tests/both.py::test_a", "tests/both.py::test_b"]
    times = {"tests/cfd.py": 12, "tests/a.py": 2, "tests/watch.py": 1, "tests/both.py": 8}
    groups = fast_gate.run_groups(selected, GROUP_OWNERS, ["tests/watch.py"], durations=times)
    assert [group["tests"] for group in groups] == [
        ["tests/cfd.py"], ["tests/both.py::test_a", "tests/both.py::test_b"],
        ["tests/a.py", "tests/new.py"], ["tests/watch.py"],
    ]
    assert groups[1]["nodes"] and groups[3]["serial"]
    assert sorted(path for group in groups for path in group["tests"]) == sorted(selected)


def test_worker_order_respects_duration_over_test_count():
    tests = [f"tests/test_{i}.py" for i in range(fast_gate.SERIAL_MAX_FILES + 1)]
    groups = fast_gate.run_groups(tests, GROUP_OWNERS, [], durations={tests[-1]: 21})
    command = fast_gate.pytest_command(groups[0], Path("j.xml"), "4", "")
    assert command[3] == tests[-1]
    assert "--no-loadscope-reorder" in command


def test_runner_split_counts_each_file_once_and_breaks_ties_by_path():
    # 9 + 3 on the first runner, 6 + 6 on the second. Both nodes cost 9 together.
    times = {"a": 9, "b": 6, "c": 6, "d": 3}
    tests = ["b", "a::two", "c", "d", "a::one"]
    expected = ({"a::one", "a::two", "d"}, {"b", "c"})
    assert fast_gate.split_tests(tests, times) == expected
    assert fast_gate.split_tests(tests[::-1], times) == expected
    assert fast_gate.split_tests(["c", "b", "a"], {}) == ({"a", "c"}, {"b"})
    assert fast_gate.split_tests(["a"], {}) == ({"a"}, set())


@pytest.mark.parametrize("runner_count", [2, 4])
def test_pr_runners_partition_the_final_selection_and_preserve_group_rules(select_for, monkeypatch, runner_count):
    monkeypatch.setattr(fast_gate, "recorded_runs", lambda changed: {
        "nodes": ["example.py::one", "example.py::two"], "sampled": None,
        "pages": ["generate.py"], "reasons": {},
    })
    changed = [".github/workflows/pr-fast.yml", "tests/docs/test_source_locators.py"]
    full = select_for(changed)
    parts = [select_for(changed, "--runner", str(i), "--runner-count", str(runner_count))
             for i in range(1, runner_count + 1)]
    assert sorted(path for part in parts for path in part["selected"]) == full["selected"]
    assert [part["generated_pages"] for part in parts] == [["generate.py"], *([[]] * (runner_count - 1))]
    assert sum(part["node"] for part in parts) == 1
    assert sorted(len(part["workflow_nodes"]) for part in parts) == [*([0] * (runner_count - 1)), 2]

    def rules(plan):
        return {test: {k: v for k, v in group.items() if k != "tests"}
                for group in plan["groups"] for test in group["tests"]}

    for part in parts:
        assert part["all_selected"] == full["selected"]
        assert part["whole"] == sorted(set(full["whole"]) & set(part["selected"]))
        assert rules(part) == {test: rules(full)[test] for test in part["selected"]}


def test_non_source_pr_uses_live_shards_without_parsing_an_unused_graph(tmp_path, monkeypatch):
    test = "tests/subsea/test_new.py"
    gates = {"subsea": ([test], ["test", "cfd"])}
    monkeypatch.setattr(generate_owners, "shard_tests", lambda root: gates)
    monkeypatch.setattr(generate_owners, "module_files", lambda root: pytest.fail("unused graph"))
    snapshot = tmp_path / "tests/OWNERS.toml"
    snapshot.parent.mkdir()
    snapshot.write_text('version = 1\n[shards.old]\ntests = []\n', encoding="utf-8")
    changed = [test, "scripts/ci/fast_gate.py"]
    owners, current = fast_gate.read_owners(tmp_path, changed)
    assert current is False
    result = fast_gate.select(changed, owners, [], tmp_path, pr=True)
    assert result["selected"] == [test]
    assert result["shards"] == ["subsea"]
    assert result["extras"] == ["cfd", "test"]


def test_matching_shards_still_check_the_source_rows(tmp_path, monkeypatch):
    monkeypatch.setattr(generate_owners, "shard_tests", lambda root: {"alpha": ([], [])})
    snapshot = tmp_path / "tests/OWNERS.toml"
    snapshot.parent.mkdir()
    header = generate_owners.HEADER + '\nversion = 1\n\n[shards.alpha]\ntests = []\nextras = []\n'
    snapshot.write_text(header, encoding="utf-8")
    assert fast_gate.read_owners(tmp_path, ["README.md"])[1] is True
    snapshot.write_text(header + '\n[sources."src/digitalmodel/old/"]\ntests = []\n', encoding="utf-8")
    assert fast_gate.read_owners(tmp_path, ["README.md"])[1] is False


@pytest.mark.parametrize("runner,count", [(0, 4), (-1, 4), (5, 4), (1, 0)])
def test_pr_runner_rejects_invalid_partition(select_for, runner, count):
    with pytest.raises(ValueError, match="--runner"):
        select_for(["README.md"], "--runner", str(runner), "--runner-count", str(count))


def test_runner_split_gathers_files_that_share_a_setup_step():
    # Before #5509 the three short history readers went to three runners, and each
    # paid the fetch of main's history (88 file seconds here). Charged once per
    # runner, they share one runner beside the 100 s file: 100 s, not 109 s.
    times = {"a": 100, "b": 20, "c": 20, "d": 20, "h1": 1, "h2": 1, "h3": 1}
    setup = {"history": ({"h1", "h2", "h3"}, 88.0)}
    assert fast_gate.split_tests(list(times), times, 4, setup) == (
        {"a"}, {"h1", "h2", "h3"}, {"b", "d"}, {"c"})
    # Without set-up costs the split is unchanged.
    assert fast_gate.split_tests(list(times), times, 4) == (
        {"a"}, {"b", "h1"}, {"c", "h2"}, {"d", "h3"})
    # Where paying twice finishes sooner (189 s against 191 s), the plain split stays.
    times.update(b=100, c=100, d=100)
    assert fast_gate.split_tests(list(times), times, 4, setup) == fast_gate.split_tests(list(times), times, 4)


def test_runner_split_pays_a_setup_twice_when_that_is_shorter():
    # 400 + 88 = 488 is more than the even share (244), so the files go one by one.
    times = {"h1": 200, "h2": 200}
    setup = {"history": ({"h1", "h2"}, 88.0)}
    assert fast_gate.split_tests(["h1", "h2"], times, 2, setup) == ({"h1"}, {"h2"})
    # A node id counts as its file.
    setup = {"history": ({"h"}, 88.0)}
    assert fast_gate.split_tests(["a", "h::one", "h::two", "b"], {"a": 5, "b": 5, "h": 1}, 2, setup) == (
        {"h::one", "h::two"}, {"a", "b"})


def test_runner_split_bundles_a_setup_group_exactly_on_the_even_share():
    # Three 1 s readers (each 10 steps of 0.1 s) and 88 s of set-up make 91 s;
    # with four 68.25 s files the even share is (273 + 3 + 88) / 4 = 91 s.
    step = sum([0.1] * 10)
    times = {"a": 68.25, "b": 68.25, "c": 68.25, "d": 68.25, "h1": step, "h2": step, "h3": step}
    setup = {"history": ({"h1", "h2", "h3"}, 88.0)}
    assert fast_gate.split_tests(list(times), times, 4, setup) == (
        {"h1", "h2", "h3"}, {"a", "d"}, {"b"}, {"c"})
    # Just past the share the readers go one by one, and each pays the fetch.
    times.update(a=68.0, b=68.0, c=68.0, d=68.0)
    assert fast_gate.split_tests(list(times), times, 4, setup) == (
        {"h1", "c"}, {"h2", "d"}, {"h3"}, {"a", "b"})


def test_setup_needs_name_the_files_of_each_setup_step(tmp_path):
    reader = tmp_path / "tests/test_reader.py"
    reader.parent.mkdir()
    reader.write_text("from x import legacy_evidence\n", encoding="utf-8")
    (tmp_path / "tests/test_plain.py").write_text("# legacy_evidence in a comment\n", encoding="utf-8")
    selected = ["tests/test_reader.py::one", "tests/test_plain.py", "tests/cfd.py",
                "tests/report_pack/test_pdf.py", "tests/docs/test_source_locators.py"]
    owners = {"shards": {"solver-smoke": {"tests": ["tests/cfd.py"], "extras": ["cfd"]}}}
    needs = fast_gate.setup_needs(selected, owners, tmp_path)
    assert {kind: files for kind, (files, _) in needs.items()} == {
        "history": {"tests/test_reader.py"}, "gmsh": {"tests/cfd.py"},
        "browser": {"tests/report_pack/test_pdf.py"}}
    assert {kind: cost for kind, (_, cost) in needs.items()} == {
        kind: seconds * fast_gate.SETUP_WORKERS for kind, seconds in fast_gate.SETUP_SECONDS.items()}
    assert fast_gate.setup_needs([], owners, tmp_path) == {
        kind: (set(), seconds * fast_gate.SETUP_WORKERS) for kind, seconds in fast_gate.SETUP_SECONDS.items()}


def test_four_runner_split_keeps_nodes_and_empty_shards():
    assert fast_gate.split_tests(["a::one", "a::two", "b"], {}, 4) == (
        {"a::one", "a::two"}, {"b"}, set(), set())
    with pytest.raises(ValueError, match="positive"):
        fast_gate.split_tests([], {}, 0)


def test_parse_cache_gives_the_same_imports_and_ignores_edited_files(tmp_path, monkeypatch):
    """The CI image stores parse results by file content (c131): a stored entry is
    used only for identical bytes, anchor package and load_only flag.

    Hand-worked: m.py imports digitalmodel.a at module level and digitalmodel.b in a
    function. load_only=True gives {digitalmodel.a}; False adds digitalmodel.b. After
    the edit to `import digitalmodel.c`, the stored entry no longer matches the bytes."""
    source = tmp_path / "m.py"
    source.write_text("import digitalmodel.a\n\ndef f():\n    import digitalmodel.b\n", encoding="utf-8")
    store = tmp_path / "parse-cache.json"
    monkeypatch.setenv(generate_owners.PARSE_CACHE_ENV, str(store))
    monkeypatch.setenv(generate_owners.PARSE_CACHE_WRITE_ENV, "1")
    tasks = [(source, "digitalmodel", True), (source, "digitalmodel", False)]
    monkeypatch.setattr(generate_owners, "_PARSED", {})
    generate_owners.prefetch(tasks)
    assert generate_owners._PARSED[tasks[0]][0] == {"digitalmodel.a"}
    assert generate_owners._PARSED[tasks[1]][0] == {"digitalmodel.a", "digitalmodel.b"}
    assert len(json.loads(store.read_text(encoding="utf-8"))["entries"]) == 2

    # Read back without parsing: the stored result is used as is.
    monkeypatch.delenv(generate_owners.PARSE_CACHE_WRITE_ENV)
    monkeypatch.setattr(generate_owners, "_PARSED", {})
    monkeypatch.setattr(generate_owners, "_parse_all", lambda tasks: (_ for _ in ()).throw(AssertionError(tasks))
                        if tasks else None)
    generate_owners.prefetch(tasks)
    assert generate_owners._PARSED[tasks[1]][0] == {"digitalmodel.a", "digitalmodel.b"}

    # An edited file misses the store and is parsed again.
    source.write_text("import digitalmodel.c\n", encoding="utf-8")
    monkeypatch.undo()
    monkeypatch.setenv(generate_owners.PARSE_CACHE_ENV, str(store))
    monkeypatch.setattr(generate_owners, "_PARSED", {})
    generate_owners.prefetch(tasks)
    assert generate_owners.imported_names(*tasks[0])[0] == {"digitalmodel.c"}


@pytest.mark.parametrize("changed, unrouted", [
    ([HELPER], [HELPER]),
    (["tests/unit/__init__.py", "docs/a.md"], ["tests/unit/__init__.py"]),
    (["docs/a.md", "scripts/ci/fast_gate.py"], []),
    (["tests/conftest.py"], []),
    (["src/digitalmodel/units.py"], []),
    (["tests/workflows/automation/test_quality_gates.py"], []),
])
def test_pr_selection_records_test_relevant_paths_that_select_no_test(select_for, changed, unrouted):
    """Issue #3346: a helper no domain owns selected nothing and the PR check passed."""
    assert select_for(changed)["unrouted"] == unrouted


@pytest.mark.parametrize("seconds, expected", [(5, []), (5.01, [HELPER])])
def test_named_reader_only_counts_if_it_runs_on_the_pr(select_for, monkeypatch, tmp_path, seconds, expected):
    reader = "tests/scripts/test_fast_gate.py"
    monkeypatch.setattr(fast_gate, "named_tests", lambda changed: {HELPER: [reader]})
    durations = tmp_path / "durations.json"
    durations.write_text(json.dumps({reader: seconds}))
    result = select_for([HELPER], "--durations", str(durations))
    assert (reader in result["selected"]) == (seconds <= 5)
    assert result["unrouted"] == expected


def test_pr_selection_rejects_malformed_paths_even_with_a_domain(select_for):
    with pytest.raises(ValueError, match="malformed changed path"):
        select_for(["tests/scripts//helper.py"])


def test_unrouted_keeps_a_path_that_another_route_covers():
    reasons = {"tests/a_helper.py": fast_gate.UNROUTED,
               "tests/b_helper.py": f"{fast_gate.UNROUTED}; named by 1 test files",
               "docs/a.md": fast_gate.UNROUTED}
    assert fast_gate.unrouted(reasons) == ["tests/a_helper.py"]


@pytest.mark.parametrize("path", [float("nan"), None, 3, "tests//a.py"])
def test_unrouted_rejects_a_malformed_path(path):
    """A path git cannot have stops the selection, so the runner and the check fail."""
    with pytest.raises(ValueError):
        fast_gate.unrouted({path: fast_gate.UNROUTED})


def test_unrouted_rejects_a_numpy_integer_path():
    np = pytest.importorskip("numpy")
    with pytest.raises(ValueError):
        fast_gate.unrouted({np.int32(3): fast_gate.UNROUTED})
