"""The fast gate runs the reference test of a workflow whose sources changed (PRO-125, #5451)."""

import json
from pathlib import Path
import sys

import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts" / "ci"))

import fast_gate  # noqa: E402
import workflow_sources  # noqa: E402

ENGINE = "src/digitalmodel/engine.py"
HYDRAULICS = "src/digitalmodel/well/drilling/hydraulics.py"
CHAIN = "src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/component_database.py"


def _record(tmp_path, workflows, atlases=None, pages=None):
    path = tmp_path / fast_gate.WORKFLOW_SOURCES
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps({"workflows": workflows, "atlases": atlases or {}, "pages": pages or {}}),
                    encoding="utf-8")
    return tmp_path


def test_changed_source_selects_the_workflow_and_atlas_that_read_it(tmp_path):
    root = _record(tmp_path,
                   {"well-hydraulics": [ENGINE, HYDRAULICS], "fpso-mooring-full": [ENGINE, CHAIN],
                    "plate-buckling": [ENGINE]},
                   {"fpso-mooring-full": [CHAIN]})
    runs = fast_gate.recorded_runs([CHAIN], root=root)
    assert runs["nodes"] == [f"{fast_gate.WORKFLOW_TEST}[fpso-mooring-full]",
                             f"{fast_gate.ATLAS_STATUS_TEST}[fpso-mooring-full]"]
    assert runs["atlases"] == ["fpso-mooring-full"]
    assert runs["sampled"] is None
    assert "1 registered workflows, 1 atlases and 0 page generators" in runs["reasons"][CHAIN]
    assert fast_gate.recorded_runs(["README.md"], root=root)["nodes"] == []
    assert fast_gate.recorded_runs([CHAIN], root=tmp_path / "no-record")["nodes"] == []


def test_above_the_limit_a_fixed_sample_runs(tmp_path):
    root = _record(tmp_path, {f"wf-{n:02d}": [ENGINE] for n in range(10)})
    first = fast_gate.recorded_runs([ENGINE], root=root, limit=4)
    assert len(first["nodes"]) == 4
    assert first["sampled"] == {"affected": 10, "run": 4}
    assert fast_gate.recorded_runs([ENGINE], root=root, limit=4)["nodes"] == first["nodes"]
    assert fast_gate.recorded_runs([ENGINE], root=root, limit=10)["sampled"] is None


def test_nodes_run_in_their_own_parallel_group_even_when_marked_slow():
    owners = {"shards": {"workflows": {"tests": ["tests/workflows/test_durable_workflows.py"],
                                       "extras": ["cad"]}}}
    nodes = [f"{fast_gate.WORKFLOW_TEST}[a]", f"{fast_gate.WORKFLOW_TEST}[b]"]
    groups = fast_gate.run_groups(["tests/x/test_plain.py", *nodes], owners, serial=[])
    (node_group,) = [group for group in groups if group.get("nodes")]
    assert node_group["tests"] == nodes
    assert node_group["extras"] == ["cad", "test"]  # the extras of the node's file
    assert fast_gate.needs(set(nodes), owners)["shards"] == ["workflows"]
    command = fast_gate.pytest_command(node_group, Path("j.xml"), "4", "", markers="not slow")
    assert command[-4:] == ["-n", "4", "--dist", "load"]
    assert "not slow" not in command  # "-m pytest" launches it; no marker filter


def test_pytest_parameter_ids_of_a_repeated_registry_id():
    assert workflow_sources.param_ids(["a", "b", "a"]) == ["a0", "b", "a1"]


def test_every_registered_workflow_and_atlas_has_a_record_entry():
    record = json.loads((ROOT / fast_gate.WORKFLOW_SOURCES).read_text(encoding="utf-8"))
    missing = workflow_sources.missing_entries(record)
    assert missing == {"workflows": [], "atlases": [], "pages": []}, (
        f"no entry in {fast_gate.WORKFLOW_SOURCES} for {missing}; "
        "run: python scripts/ci/workflow_sources.py generate")
    stale = sorted(set(record["workflows"]) - set(workflow_sources.expected_ids()[0]))
    assert stale == [], f"entries for workflows no longer registered: {stale}"
    # A workflow that ran has sources; one skipped offline is listed as such.
    for wid, files in record["workflows"].items():
        assert files or record["outcomes"].get(f"workflows/{wid}") == "skipped", wid
        assert all(path.startswith("src/digitalmodel/") and (ROOT / path).is_file() for path in files), wid
    for wid, files in record["atlases"].items():
        assert files, wid


@pytest.mark.parametrize("path, workflow", [
    (HYDRAULICS, "well-hydraulics"),  # #5441 changed the annulus friction it pins
    (CHAIN, "fpso-mooring-full"),  # #5446 changed chain EA
])
def test_record_maps_the_sources_of_5441_and_5446(path, workflow):
    record = json.loads((ROOT / fast_gate.WORKFLOW_SOURCES).read_text(encoding="utf-8"))
    assert path in record["workflows"][workflow]


SHOWCASE = "examples/demos/asset_integrity/ffs_showcase.py"
COORDINATOR = "src/digitalmodel/asset_integrity/assessment/ffs_coordinator.py"


def test_changed_source_rebuilds_only_the_pages_whose_generator_reads_it(tmp_path):
    """#5453 changed the FFS coordinator; the showcase page it feeds was left stale."""
    root = _record(tmp_path, {}, pages={SHOWCASE: [COORDINATOR], "scripts/other.py": [ENGINE]})
    runs = fast_gate.recorded_runs([COORDINATOR], root=root)
    assert runs["pages"] == [SHOWCASE] and runs["nodes"] == []
    assert fast_gate.recorded_runs([SHOWCASE], root=root)["pages"] == [SHOWCASE]  # the generator itself
    command = fast_gate.page_check_command([SHOWCASE], "")
    assert command[1:] == ["scripts/check_generated_html.py", "--check", "--only", SHOWCASE]


def test_a_registry_change_selects_the_record_completeness_check():
    assert "tests/scripts/test_fast_gate_workflows.py" in fast_gate.ATLAS_TESTS
    assert fast_gate.ATLAS_REGISTRY in fast_gate.atlas_basis()
    assert "tests/scripts/test_fast_gate_workflows.py" in fast_gate.read_list(
        ROOT / "scripts/ci/ci_harness_tests.txt")


def test_record_maps_the_source_of_5453_to_the_showcase_page():
    record = json.loads((ROOT / fast_gate.WORKFLOW_SOURCES).read_text(encoding="utf-8"))
    assert COORDINATOR in record["pages"][SHOWCASE]


def test_page_check_selects_registered_generators_only():
    sys.path.insert(0, str(ROOT / "scripts"))
    import check_generated_html as pages

    (entry,) = pages.select_generators([SHOWCASE])
    assert entry.outputs == ("docs/api/ffs/ffs-showcase.html",)
    assert pages.select_generators([]) == pages.GENERATORS
    with pytest.raises(ValueError, match="not a registered generator"):
        pages.select_generators(["scripts/none.py"])


@pytest.mark.parametrize("change,script", [
    ("docs/api/structural/wall-thickness-3d-explorer.json", "build_wall_thickness_3d_page.py"),
    ("scripts/capabilities/build_wall_thickness_3d.py", "build_wall_thickness_3d_page.py"),
    ("docs/api/ffs/ffs-showcase.html", "ffs_showcase.py"),
    ("examples/workflows/pipeline-ffs-assessment/input.yml", "build_pipeline_ffs_report.py"),
    ("scripts/capabilities/self_elevating_monitoring.html.template", "build_self_elevating_monitoring.py"),
    ("docs/registry/workflows.yaml", "build_ffs_readiness.py"),
    ("docs/registry/workflows/added.yaml", "build_ffs_readiness.py"),
    ("src/digitalmodel/workflow_registry.py", "build_ffs_readiness.py"),
    ("docs/api/cfd/cases/maccamy_fuchs/mf_results.json", "build_maccamy_fuchs.py"),
])
def test_non_imported_page_dependencies(change, script):
    runs = fast_gate.recorded_runs([change])
    assert script in {Path(page).name for page in runs["pages"]}
    assert change in runs["reasons"]


def test_page_registry_change_checks_every_generator():
    assert set(fast_gate.recorded_runs(["scripts/check_generated_html.py"])["pages"]) == set(
        workflow_sources.page_generators())


@pytest.mark.parametrize("change,expected", [
    ("src/digitalmodel/production_engineering/vlp_correlations.py", "test_production_nde_agent_packs.py"),
    ("src/digitalmodel/geotechnical/piles.py", "test_implementation_map_families.py"),
    ("docs/domains/orcaflex/templates/mooring_systems/calm_buoy/base.yml", "test_exact_limit_risers_moorings.py"),
    ("config/pipe/sample.yml", "test_database_register.py"),
    ("examples/workflows/riser-worked-configurations/drilling-762m.yml", "test_drilling_riser_worked_configurations.py"),
])
def test_publication_check_survives_time_filter(change, expected):
    paths = fast_gate.publication_tests([change], [])
    paths.update(node.partition("::")[0] for node in fast_gate.pinned_nodes([change])["nodes"])
    assert expected in {Path(path).name for path in paths}


@pytest.mark.parametrize("paths,docs,atlas", [
    (["changelog.d/change.md", "docs/audits/results.md", "tests/other/test_example.py",
      "src/digitalmodel/tug/bollard_pull.py"], False, False),
    (["docs/api/index.md"], True, False),
    (["mkdocs.yml"], True, False),
    (["docs/domains/diffraction/g4-evidence.html"], True, False),
    (["examples/workflows/fpso-mooring-atlas-query/input.yml"], False, True),
    (["config/markdown-link-check.json"], True, False),
    (["docs/registry/module-routing.yaml"], True, False),
    (["src/digitalmodel/new_domain/__init__.py"], True, False),
    (["src/digitalmodel/engine.py"], True, False),
    ([COORDINATOR], True, False),
    (["examples/workflows/pipeline-ffs-assessment/assumptions.yml"], True, False),
    (["tests/drilling_riser/fixtures/example.yml"], True, False),
    (["atlases/drilling_riser_operability/default.txt"], True, True),
    (["atlases/code_check/default.txt"], False, True),
    (["tests/parametric/test_refresh.py"], False, True),
    (["src/digitalmodel/parametric/query.py"], True, True),
    (["examples/workflows/mooring-fatigue/input.yml"], False, True),
    (["docs/registry/workflows.yaml"], True, True),
    ([".github/workflows/docs.yml"], True, False),
    ([".github/workflows/parametric-atlas-drift.yml"], False, True),
    (["uv.lock"], True, True),
    (["pyproject.toml"], True, True),
    (["tests/other/file.py"] * 301 + [SHOWCASE, "atlases/code_check/default.txt"], True, True),
])
def test_optional_pr_workflows_follow_their_inputs(paths, docs, atlas):
    from pr_workflows import select

    assert select(paths) == {"docs": docs, "atlas": atlas}


def test_atlas_inputs_are_read_from_a_sparse_checkout(tmp_path):
    """The pull request path check has the registry, but not the workflow inputs."""
    import shutil

    shutil.copytree(ROOT / "docs/registry", tmp_path / "docs/registry")
    refresh = tmp_path / fast_gate.ATLAS_REFRESH
    refresh.parent.mkdir(parents=True)
    shutil.copy(ROOT / fast_gate.ATLAS_REFRESH, refresh)
    assert fast_gate.atlas_basis(tmp_path) == fast_gate.atlas_basis()


def test_paths_can_import_from_workflow_sparse_checkout(tmp_path):
    """Exercise the imports with only Python sources in the workflow's cones."""
    import shutil
    import subprocess

    import yaml

    workflow = yaml.safe_load(
        (ROOT / ".github/workflows/pr-docs-atlas.yml").read_text()
    )
    checkout = workflow["jobs"]["paths"]["steps"][0]["with"]
    for directory in checkout["sparse-checkout"].splitlines():
        cone = ROOT / directory
        sources = list(cone.rglob("*.py"))
        for parent in cone.relative_to(ROOT).parents:
            sources.extend((ROOT / parent).glob("*.py"))
        for source in sources:
            target = tmp_path / source.relative_to(ROOT)
            target.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(source, target)
    shutil.copy(ROOT / "pyproject.toml", tmp_path)
    subprocess.run(
        [
            sys.executable,
            "-I",
            "-S",
            "-c",
            "import sys; sys.path[:0] = ['scripts/ci', sys.argv[1]]; import pr_workflows",
            str(Path(yaml.__file__).parents[1]),
        ],
        cwd=tmp_path,
        check=True,
    )
