# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Validate live references and test reproducible snapshot diagnostics."""

import copy
import hashlib
import importlib.util
import os
from pathlib import Path
import sys

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
MAP_PATH = ROOT / "docs/registry/implementation-map.yaml"
_SPEC = importlib.util.spec_from_file_location(
    "implementation_map_generator", ROOT / "scripts/generate_implementation_map.py")
_MODULE = importlib.util.module_from_spec(_SPEC)
_SPEC.loader.exec_module(_MODULE)
FAMILY_IDS = _MODULE.FAMILY_IDS
REQUIRED_KEYS = _MODULE.REQUIRED_KEYS
check_map = _MODULE.check_map


@pytest.fixture(scope="module")
def map_document():
    return yaml.load(MAP_PATH.read_text(encoding="utf-8"), Loader=_MODULE.InventorySafeLoader)


@pytest.fixture(scope="module")
def sources():
    """Parse each source file of this checkout once for the module."""
    return _MODULE.Sources(ROOT)


def test_implementation_map_references(map_document, sources):
    assert check_map(map_document, ROOT, sources) == []
    stale = _MODULE.map_staleness(map_document, ROOT, sources)
    if stale:
        import logging
        logging.getLogger(__name__).warning(
            "Implementation map snapshot has %s staleness diagnostics; run the generator to inspect drift.", len(stale))


def test_unresolved_counts_follow_the_recorded_candidates(map_document):
    """Moving several helpers to one definition changes the family totals."""
    for family in map_document["families"]:
        pending = sum(
            row.get("disposition") == "needs_review" and family["id"] in row["families"]
            for row in map_document["rejected_candidates"]
        )
        assert family["reconciliation"]["unresolved_definitions"] == pending, family["id"]


def test_ocimf_snapshot_has_one_canonical_implementation(map_document):
    """The removed twin must not survive as duplicate canonical evidence."""
    path = "src/digitalmodel/marine_ops/marine_engineering/environmental_loading/ocimf.py"
    family = next(f for f in map_document["families"]
                  if f["id"] == "wind-and-current-force-routes")
    rows = [row for row in family["implementations"] if row["path"] == path]
    assert len(rows) == 3
    assert {row["symbol"] for row in rows} == {
        "OCIMFDatabase.get_coefficients",
        "EnvironmentalForces.calculate_total_forces",
        "create_sample_database",
    }
    # Snapshot coordinates and digests may drift; consistency within the
    # snapshot must hold without turning staleness into a reference failure.
    assert len({row["file_sha256"] for row in rows}) == 1
    for row in rows:
        assert row["relation"] == "independent"
    for group in map_document["identical_body_groups"]:
        if any(row["path"] == path for row in group["members"]):
            identities = [(row["path"], row["symbol"]) for row in group["members"]]
            assert len(identities) == len(set(identities))


@pytest.mark.parametrize("write", [False, True])
@pytest.mark.parametrize("text,problem", [
    ("agent_packs: {first: retained}\nagent_packs: {second: retained}\n", "duplicate mapping key"),
    ("agent_packs:\n  first: retained\n  first: replaced\n", "duplicate mapping key"),
    ("agent_packs: {first: retained, first: retained}\n", "duplicate mapping key"),
    ("defaults: &packs {first: retained}\nagent_packs: {<<: *packs, first: replaced}\n",
     "duplicate mapping key"),
    ("agent_packs: {<<: {first: retained}, <<: {second: retained}}\n", "duplicate mapping key"),
    ("agent_packs:\n  <<: {first: retained}\n  <<: {second: retained}\n", "duplicate mapping key"),
    ("agent_packs: {<<: {<<: {first: retained}, <<: {second: retained}}}\n", "duplicate mapping key"),
    ("agent_packs: {<<: [{<<: {first: retained}, <<: {second: retained}}]}\n", "duplicate mapping key"),
    ("defaults: &packs {first: retained}\nagent_packs: {<<: *packs, <<: {second: retained}}\n",
     "duplicate mapping key"),
    ("agent_packs: !!map scalar\n", "expected a mapping node"),
    ("agent_packs: !!map [item]\n", "expected a mapping node"),
    ("!!map scalar\n", "expected a mapping node"),
    ("!!map [item]\n", "expected a mapping node"),
    ("? [item]\n: retained\n", "unhashable mapping key"),
    ("agent_packs: {<<: [{first: retained}, {first: replaced}]}\n", "duplicate mapping key"),
    ("agent_packs: [{first: retained, first: replaced}]\n", "duplicate mapping key"),
    ("defaults: &packs {first: retained, first: replaced}\nagent_packs: *packs\n", "duplicate mapping key"),
    ("agent_packs: !!set {first: null, first: null}\n", "duplicate mapping key"),
], ids=["top-level", "nested", "flow", "merged", "repeated-merge-flow", "repeated-merge-block",
        "inline-repeated-merge", "sequence-repeated-merge", "aliased-repeated-merge",
        "tagged-scalar", "tagged-sequence", "root-tagged-scalar", "root-tagged-sequence",
        "unhashable", "merge-sequence-collision", "sequence-duplicate", "anchored-duplicate",
        "set-duplicate"])
def test_invalid_yaml_mappings_are_rejected_before_inventory_work(
        tmp_path, monkeypatch, capsys, text, problem, write):
    """Invalid mappings must not reach validation, regeneration or output writes."""
    import sys

    module = generator()
    target = tmp_path / "map.yaml"
    target.write_text(text, encoding="utf-8", newline="\n")
    checkpoint = tmp_path / "checkpoint.json"
    checkpoint.write_text("retained checkpoint", encoding="utf-8", newline="\n")
    calls = []

    def record(name, result):
        def called(*args):
            calls.append(name)
            return result
        return called

    monkeypatch.setattr(module, "check_map", record("check", []))
    monkeypatch.setattr(module, "map_staleness", record("staleness", []))
    monkeypatch.setattr(module, "regenerate", record("regenerate", {}))
    monkeypatch.setattr(module, "render_map", record("render", text))
    args = ["generator", "--root", str(tmp_path), "--map", "map.yaml"]
    if write:
        args += ["--write", "--checkpoint", str(checkpoint)]
    monkeypatch.setattr(sys, "argv", args)

    with pytest.raises(SystemExit) as error:
        module.main()
    assert error.value.code == 2
    output = capsys.readouterr()
    assert problem in output.err
    assert "Traceback" not in output.err
    assert output.out == ""
    assert calls == []
    assert target.read_bytes() == text.encode("utf-8")
    assert checkpoint.read_bytes() == b"retained checkpoint"


@pytest.mark.parametrize("write", [False, True])
@pytest.mark.parametrize("value", ["scalar", "[item]"])
def test_malformed_mapping_cli_exits_without_a_traceback(tmp_path, value, write):
    """Interpreter-level failures must remain sanitized CLI errors without writes."""
    import subprocess

    text = f"agent_packs: !!map {value}\n"
    target = tmp_path / "map.yaml"
    target.write_text(text, encoding="utf-8", newline="\n")
    checkpoint = tmp_path / "checkpoint.json"
    checkpoint.write_text("retained checkpoint", encoding="utf-8", newline="\n")
    args = [sys.executable, str(ROOT / "scripts/generate_implementation_map.py"),
            "--root", str(tmp_path), "--map", "map.yaml"]
    if write:
        args += ["--write", "--checkpoint", str(checkpoint)]
    environment = {key: value for key, value in os.environ.items()
                   if key not in ("GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR", "GIT_INDEX_FILE")}
    result = subprocess.run(args, capture_output=True, text=True, encoding="utf-8",
                            env=environment, timeout=30)
    assert result.returncode == 2
    assert "expected a mapping node" in result.stderr
    assert "Traceback" not in result.stderr
    assert result.stdout == ""
    assert target.read_bytes() == text.encode("utf-8")
    assert checkpoint.read_bytes() == b"retained checkpoint"


@pytest.mark.parametrize("text", [
    "defaults: &packs {first: retained, enabled: yes}\n"
    "agent_packs: *packs\nother: {<<: *packs, second: retained}\n",
    "defaults: &packs {first: retained}\nagent_packs: *packs\n"
    "other: {<<: [*packs, {second: retained}], third: retained}\n",
    "defaults: &packs !!map {first: retained}\nagent_packs: *packs\n",
], ids=["scalars-and-aliases", "merge-sequence", "tagged-mapping"])
def test_inventory_yaml_loader_preserves_safe_values_and_aliases(text):
    """Strict inventory reads retain PyYAML scalar and anchor semantics."""
    doc = yaml.load(text, Loader=generator().InventorySafeLoader)
    assert doc == yaml.safe_load(text)
    assert doc["agent_packs"] is doc["defaults"]
    # The inventory policy is local; unrelated PyYAML readers keep their loader.
    assert yaml.safe_load("first: retained\nfirst: replaced\n") == {"first": "replaced"}


def test_missing_path_is_reported(map_document, sources):
    doc = copy.deepcopy(map_document)
    missing = "src/implementation_map_missing_probe.py"
    doc["families"][0]["implementations"][0]["path"] = missing
    problems = check_map(doc, ROOT, sources)
    assert any(missing in problem for problem in problems), problems


# Mutation fixtures keep checkout-wide validation out of the negative tests.


@pytest.fixture
def sample(tmp_path):
    source = tmp_path / "sample.py"
    source.write_text("class First:\n    def calculate(self):\n        return 1\n\nclass Second:\n    def calculate(self):\n        return 2\n",
                      encoding="utf-8", newline="\n")
    entry = {"path": "sample.py", "symbol": "First.calculate", "line": 2,
             "file_sha256": hashlib.sha256(source.read_bytes()).hexdigest()}
    doc = {key: [] for key in REQUIRED_KEYS}
    doc.update(schema_version=1, repository="sample", revision="a" * 40,
               searched={}, notes=[], families=[
                   {"id": name, "implementations": [copy.deepcopy(entry)],
                    "search_signals": [{"search": "algorithm", "pattern": "calculate"}]}
                   for name in dict.fromkeys((*FAMILY_IDS, "linear-wave-kinematics"))
               ], known_defects=[{"number": n} for n in (2050, 2107, 2543)])
    return doc, tmp_path


def generator():
    return _MODULE


def test_shifted_line_is_staleness_not_reference_failure(sample):
    doc, root = sample
    doc["families"][0]["implementations"][0]["line"] = 999
    assert check_map(doc, root) == []
    assert any("line drift" in p for p in generator().map_staleness(doc, root))


def test_same_named_method_does_not_satisfy_wrong_qualified_symbol(sample):
    doc, root = sample
    doc["families"][0]["implementations"][0]["symbol"] = "Missing.calculate"
    assert any("symbol" in p for p in check_map(doc, root))


def test_interior_line_is_reported_as_staleness(sample):
    doc, root = sample
    doc["families"][0]["implementations"][0]["line"] = 3
    assert any("line drift" in p for p in generator().map_staleness(doc, root))


def test_missing_linear_wave_family_is_reported(sample):
    doc, root = sample
    doc["families"] = [f for f in doc["families"] if f["id"] != "linear-wave-kinematics"]
    assert any("linear-wave-kinematics" in p for p in check_map(doc, root))


def test_missing_known_defect_is_reported(sample):
    doc, root = sample
    doc["known_defects"] = doc["known_defects"][1:]
    assert any("2050" in p for p in check_map(doc, root))


def test_file_and_group_digest_drift_is_reported(sample):
    doc, root = sample
    doc["families"][0]["implementations"][0]["file_sha256"] = "0" * 64
    doc["byte_identical_groups"] = [{"id": "copy", "sha256": "0" * 64,
                                     "paths": ["sample.py"]}]
    doc["identical_body_groups"] = [{"id": "body", "sha256": "0" * 64,
                                    "members": [doc["families"][0]["implementations"][0]]}]
    assert check_map(doc, root) == []
    stale = generator().map_staleness(doc, root)
    assert all(any(kind in p for p in stale) for kind in
               ("file digest drift", "byte group drift", "body group drift"))


def test_generator_reconciles_named_definitions_not_whole_file_rejections(sample):
    doc, root = sample
    doc["rejected_candidates"] = [{"path": "sample.py", "symbol": None,
                                     "families": [FAMILY_IDS[0]], "reason": "prose"}]
    module = generator()
    result = module.regenerate(doc, root, tracked_paths=["sample.py"], revision="b" * 40)
    family = result["families"][0]
    assert family["coverage"] == "partial"
    rejected = [r for r in result["rejected_candidates"] if r.get("symbol") == "Second.calculate"]
    assert rejected and FAMILY_IDS[0] in rejected[0]["families"]
    assert rejected[0]["disposition"] == "needs_review"
    assert family["reconciliation"]["unresolved_definitions"] == 1
    assert result["revision"] == "b" * 40
    assert result["searched"]["tracked_files"] == 1
    assert result["searched"]["text_files_searched"] == 1
    assert result == module.regenerate(result, root, tracked_paths=["sample.py"], revision="b" * 40)


@pytest.mark.parametrize("family,path,symbol", [
    ("dnv-rp-e305-on-bottom-stability", "subsea/on_bottom_stability/dnv_rp_f109.py", "generalized_stability_check"),
    ("wind-and-current-force-routes", "subsea/on_bottom_stability/dnv_rp_f109.py", "hydrodynamic_force_per_meter"),
    ("dnv-rp-e305-on-bottom-stability", "subsea/on_bottom_stability/simplified.py", "submerged_weight"),
    ("sn-curves-and-miner-damage", "structural/fatigue/sn_curves.py", "BilinearSNCurve.get_stress_range"),
    ("sn-curves-and-miner-damage", "subsea/pipeline/free_span/_bilinear_sn.py", "BilinearSNCurve.get_allowable_cycles"),
    ("catenary-mooring-line-statics", "subsea/catenary_riser/simple_catenary.py", "SimpleCatenaryAnalyzer.calculate_tension_along_riser"),
    ("catenary-mooring-line-statics", "marine_ops/marine_analysis/catenary/simplified.py", "SimplifiedCatenarySolver.calculate_forces"),
    ("wave-spectra", "fatigue/fatg.py", "fatg_significant_stress_range"),
    ("linear-wave-kinematics", "hydrodynamics/planing_hull/solver.py", "PlaningMotionSolver._wave_number"),
    ("linear-wave-kinematics", "solvers/openfoam/hull_free_surface.py", "deep_water_wavelength"),
    ("linear-wave-kinematics", "solvers/openfoam/validation/wave_excited_body_rao.py", "group_velocity"),
])
def test_reviewed_family_members_are_mapped(family, path, symbol, map_document):
    doc = map_document
    entries = next(f for f in doc["families"] if f["id"] == family)["implementations"]
    assert any(e["path"] == "src/digitalmodel/" + path and e["symbol"] == symbol for e in entries)


def test_generator_normalizes_recorded_escaped_patterns(sample):
    doc, root = sample
    doc["families"][0]["search_signals"][0]["pattern"] = r"\\bcalculate\\b"
    result = generator().regenerate(doc, root, tracked_paths=["sample.py"], revision="b" * 40)
    assert result["families"][0]["reconciliation"]["matched_definitions"] == 2


def test_generator_preserves_unchanged_yaml_bytes():
    text = "schema_version: 1\nnotes: ['a note']\nfamilies: []\n"
    assert generator().render_map(text, yaml.safe_load(text)) == text


def test_path_escape_is_rejected(sample):
    doc, root = sample
    doc["families"][0]["implementations"][0]["path"] = "../sample.py"
    assert any("path" in p for p in check_map(doc, root))


def test_symlink_escape_is_rejected(sample, tmp_path_factory):
    doc, root = sample
    outside = tmp_path_factory.mktemp("outside") / "source.py"
    outside.write_text("class First:\n    def calculate(self):\n        return 1\n",
                       encoding="utf-8", newline="\n")
    (root / "escaped.py").symlink_to(outside)
    doc["families"][0]["implementations"][0]["path"] = "escaped.py"
    assert any("path" in p for p in check_map(doc, root))


def test_regeneration_does_not_reuse_changed_scalar_anchors():
    text = "first: &ref old\nsecond: *ref\nthird: [*ref]\n"
    changed = {"first": "new", "second": "another", "third": ["old"]}
    assert yaml.safe_load(generator().render_map(text, changed)) == changed


def test_regeneration_does_not_mutate_other_alias_consumers():
    text = "first: &rows [one, two]\nsecond: *rows\n"
    changed = {"first": ["one", "changed"], "second": ["one", "two"]}
    assert yaml.safe_load(generator().render_map(text, changed)) == changed


def test_decorated_definition_accepts_definition_or_first_decorator(sample):
    doc, root = sample
    (root / "sample.py").write_text(
        "class First:\n    @staticmethod\n    def calculate():\n        return 1\n",
        encoding="utf-8", newline="\n")
    for line in (2, 3):
        for family in doc["families"]:
            family["implementations"][0]["line"] = line
        assert check_map(doc, root) == []
        assert not any("line drift" in p for p in generator().map_staleness(doc, root))


def test_diverged_copy_warns_without_losing_symbol_validity(sample):
    doc, root = sample
    (root / "copy.py").write_bytes((root / "sample.py").read_bytes())
    entry = copy.deepcopy(doc["families"][0]["implementations"][0])
    entry["path"] = "copy.py"
    doc["families"][0]["implementations"].append(entry)
    result = generator().regenerate(doc, root, tracked_paths=["sample.py", "copy.py"], revision="b" * 40)
    assert generator().map_staleness(result, root) == []
    (root / "copy.py").write_text(
        (root / "copy.py").read_text(encoding="utf-8").replace("return 1", "return 9"),
        encoding="utf-8", newline="\n")
    assert check_map(result, root) == []
    stale = generator().map_staleness(result, root)
    assert any("byte group drift" in p for p in stale)
    assert any("body group drift" in p for p in stale)


def test_reference_check_runs_in_ci_harness():
    workflow = yaml.safe_load((ROOT / ".github/workflows/quality-gates-by-domain.yml").read_text(encoding="utf-8"))
    job = workflow["jobs"]["ci-harness-tests"]
    assert "if" not in job
    assert any("tests/docs/test_implementation_map.py" in step.get("run", "") for step in job["steps"])
    assert any("tests/docs/test_implementation_map_search.py" in step.get("run", "") for step in job["steps"])


def test_git_reads_ignore_inherited_repository_bindings(tmp_path, monkeypatch):
    import os

    module = generator()
    expected = module.git_output(ROOT, "rev-parse", "HEAD")
    invalid = tmp_path / "invalid-repository"
    invalid.mkdir()
    names = ("GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR")
    for name in names:
        monkeypatch.setenv(name, str(invalid))
    assert module.git_output(ROOT, "rev-parse", "HEAD") == expected
    assert all(os.environ[name] == str(invalid) for name in names)


def test_empty_seed_directory_is_reported(sample):
    doc, root = sample
    (root / "empty").mkdir()
    doc["seed_verification"] = [{"path": "empty", "exists": "yes"}]
    assert any("empty seed" in p for p in check_map(doc, root))


def test_moved_seed_requires_its_qualified_destination_symbol(sample):
    doc, root = sample
    doc["seed_verification"] = [{"path": "old.py", "exists": "no", "status": "moved",
                                 "moved_to": "sample.py", "symbol": "Absent.calculate"}]
    assert any("symbol" in p for p in check_map(doc, root))


def test_long_numeric_reports_have_bounded_search_cost(sample, map_document):
    import json
    import subprocess
    import sys

    doc, root = sample
    signal = next(f for f in map_document["families"] if f["id"] == "wind-and-current-force-routes")["search_signals"][0]
    doc["families"][0]["search_signals"] = [signal]
    (root / "numeric-report.txt").write_text("0.5 " * 200000, encoding="utf-8", newline="\n")
    (root / "document.json").write_text(json.dumps(doc), encoding="utf-8", newline="\n")
    program = """
import importlib.util, json, pathlib, sys
spec = importlib.util.spec_from_file_location('map_generator', sys.argv[1])
module = importlib.util.module_from_spec(spec)
spec.loader.exec_module(module)
root = pathlib.Path(sys.argv[2])
doc = json.loads((root / 'document.json').read_text(encoding='utf-8'))
result = module.regenerate(doc, root, tracked_paths=['sample.py', 'numeric-report.txt'], revision='b' * 40)
assert result['searched']['text_files_searched'] == 2
assert result['families'][0]['search_audit'][0]['matching_files'] == 0
"""
    subprocess.run([sys.executable, "-c", program,
                    str(ROOT / "scripts/generate_implementation_map.py"), str(root)],
                   check=True, capture_output=True, text=True, encoding="utf-8", timeout=30)


@pytest.mark.parametrize("path,symbol", [
    ("removed.py", "First.calculate"), ("sample.py", "Removed.calculate"),
])
def test_regeneration_drops_missing_curated_rejections(sample, path, symbol):
    doc, root = sample
    doc["rejected_candidates"] = [{
        "path": path, "symbol": symbol, "families": [FAMILY_IDS[0]],
        "reason": "Previously inspected candidate",
    }]
    result = generator().regenerate(doc, root, tracked_paths=["sample.py"], revision="b" * 40)
    assert check_map(result, root) == []
    assert not any(r["path"] == path and r.get("symbol") == symbol
                   for r in result["rejected_candidates"])


def test_mapped_definition_cannot_be_rejected_in_same_family(sample):
    doc, root = sample
    doc["rejected_candidates"] = [{
        "path": "sample.py", "symbol": "First.calculate",
        "families": [FAMILY_IDS[0]], "reason": "Presentation only",
    }]
    assert any("mapped and rejected" in p for p in check_map(doc, root))
    result = generator().regenerate(doc, root, tracked_paths=["sample.py"], revision="b" * 40)
    assert check_map(result, root) == []
    assert not any(r.get("symbol") == "First.calculate"
                   for r in result["rejected_candidates"])


def test_rejection_in_another_family_is_retained(sample):
    doc, root = sample
    doc["families"][1]["implementations"][0]["symbol"] = "Second.calculate"
    doc["rejected_candidates"] = [{
        "path": "sample.py", "symbol": "First.calculate",
        "families": [FAMILY_IDS[0], FAMILY_IDS[1]], "reason": "Presentation only",
    }]
    result = generator().regenerate(doc, root, tracked_paths=["sample.py"], revision="b" * 40)
    rejected = [r for r in result["rejected_candidates"]
                if r.get("symbol") == "First.calculate"]
    assert len(rejected) == 1
    assert rejected[0]["families"] == [FAMILY_IDS[1]]
    assert check_map(result, root) == []


def test_ci_harness_prints_staleness_diagnostics():
    workflow = yaml.safe_load((ROOT / ".github/workflows/quality-gates-by-domain.yml").read_text(encoding="utf-8"))
    steps = workflow["jobs"]["ci-harness-tests"]["steps"]
    commands = [step.get("run", "") for step in steps]
    assert any("python scripts/generate_implementation_map.py" in command
               and "--write" not in command for command in commands)


@pytest.mark.parametrize("directory_link", [False, True], ids=["file-link", "directory-link"])
def test_inventory_excludes_external_links_without_reading_them(
        sample, tmp_path_factory, directory_link):
    doc, root = sample
    outside = tmp_path_factory.mktemp("external_inventory") / "source.py"
    outside.write_text("external source must not be searched", encoding="utf-8", newline="\n")
    if directory_link:
        (root / "external").symlink_to(outside.parent, target_is_directory=True)
        path = "external/source.py"
    else:
        (root / "external.py").symlink_to(outside)
        path = "external.py"
    texts, _, exclusions = generator().inventory(root, ["sample.py", path])
    assert set(texts) == {"sample.py"}
    assert exclusions["external_links"] == 1
    doc["families"][0]["implementations"][0]["path"] = path
    assert any("escaping path" in p for p in check_map(doc, root))


@pytest.mark.parametrize("directory_link", [False, True], ids=["file-link", "directory-link"])
def test_inventory_retains_internal_links(sample, directory_link):
    doc, root = sample
    if directory_link:
        (root / "internal").symlink_to(root, target_is_directory=True)
        path = "internal/sample.py"
    else:
        (root / "internal.py").symlink_to(root / "sample.py")
        path = "internal.py"
    texts, _, exclusions = generator().inventory(root, ["sample.py", path])
    assert set(texts) == {"sample.py", path}
    assert texts[path] == texts["sample.py"]
    assert "external_links" not in exclusions
    doc["families"][0]["implementations"][0]["path"] = path
    assert check_map(doc, root) == []


@pytest.mark.skipif(sys.platform != "win32", reason="Windows junction creation requires Windows")
def test_inventory_excludes_external_junction(sample, tmp_path_factory):
    """Junctions must be excluded even when they are not reported as symlinks."""
    import _winapi

    doc, root = sample
    outside = tmp_path_factory.mktemp("external_junction") / "source.py"
    original = b"external source must not be searched"
    outside.write_bytes(original)
    link = root / "external"
    _winapi.CreateJunction(str(outside.parent), str(link))
    try:
        assert not link.is_symlink()
        texts, _, exclusions = generator().inventory(root, ["sample.py", "external/source.py"])
        assert set(texts) == {"sample.py"}
        assert exclusions["external_links"] == 1
        doc["families"][0]["implementations"][0]["path"] = "external/source.py"
        assert any("escaping path" in problem for problem in check_map(doc, root))
    finally:
        link.unlink()
    assert outside.read_bytes() == original


def test_registry_generator_has_a_reasoned_non_html_classification():
    import sys
    sys.path.insert(0, str(ROOT / "scripts"))
    try:
        import check_generated_html as checker
        path = "scripts/generate_implementation_map.py"
        assert path in checker.discover_candidate_generators(ROOT)
        assert checker.DISCOVERY_FALSE_POSITIVES.get(path, "").strip()
        assert not any(path in problem for problem in checker.validate_registry(ROOT))
    finally:
        sys.path.remove(str(ROOT / "scripts"))
