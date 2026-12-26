"""Offline qualification packaging preserves inputs and reports reference differences."""
import importlib.util
import hashlib
import json
from pathlib import Path
import sys

import pytest

from digitalmodel.solvers.smoke.model_manifest import verify_manifest

SCRIPT = Path(__file__).resolve().parents[3] / "scripts/prepare_mooring_qualification.py"


def test_packaging_fixture_without_optional_api(monkeypatch):
    monkeypatch.setitem(sys.modules, "OrcFxAPI", None)
    prior_path = sys.path[:]
    assert packaging.__wrapped__(monkeypatch).prepare_bundle
    assert sys.path == prior_path


@pytest.fixture
def packaging(monkeypatch):
    monkeypatch.setenv("PYTHONHASHSEED", "0")

    def prohibited(*args, **kwargs):
        pytest.fail("packaging attempted native construction")

    api = sys.modules.get("OrcFxAPI")
    if api is not None:
        monkeypatch.setattr(api, "Model", prohibited)
    # Exercise the offline route even on workstations with the API installed.
    monkeypatch.setitem(sys.modules, "OrcFxAPI", None)
    spec = importlib.util.spec_from_file_location("qualification_packaging", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    prior_path = sys.path[:]
    try:
        spec.loader.exec_module(module)
    finally:
        sys.path[:] = prior_path
    return module


def test_existing_output_is_rejected_without_changes(packaging, tmp_path):
    marker = tmp_path / "keep.txt"
    marker.write_text("original")
    with pytest.raises((ValueError, FileExistsError)):
        packaging.prepare_bundle(tmp_path)
    assert marker.read_text() == "original"
    assert list(tmp_path.iterdir()) == [marker]


@pytest.mark.parametrize("seed", [None, "1"])
def test_seed_required_before_writing(packaging, tmp_path, monkeypatch, seed):
    monkeypatch.delenv("PYTHONHASHSEED", raising=False)
    if seed is not None:
        monkeypatch.setenv("PYTHONHASHSEED", seed)
    output = tmp_path / "output"
    with pytest.raises(ValueError, match="seed"):
        packaging.prepare_bundle(output)
    assert not output.exists()


def test_complete_bundle_and_reference_differences(packaging, tmp_path):
    original = packaging.SOURCE.read_bytes()
    manifest_path = packaging.prepare_bundle(tmp_path / "output")
    data = verify_manifest(manifest_path)
    root = data["_root"]
    assert not (root / "failed-generation").exists()
    assert (root / "source/spec.yml").read_bytes() == original
    assert packaging.SOURCE.read_bytes() == original
    actual = {p.relative_to(root).as_posix() for p in (root / "bundle").rglob("*") if p.is_file()}
    control = tmp_path / "control"
    packaging.ModularModelGenerator(packaging.SOURCE).generate(control)
    assert {p.relative_to(control).as_posix(): p.read_bytes()
            for p in control.rglob("*") if p.is_file()} == {
        p.relative_to(root / "bundle").as_posix(): p.read_bytes()
        for p in (root / "bundle").rglob("*") if p.is_file()
    }
    listed = {item["path"] for item in data["files"]}
    assert actual | {"source/spec.yml"} == listed
    assert [x["path"] for x in data["files"]] == sorted(listed)
    assert data["master"] == "bundle/master.yml"
    differences = json.loads((root / "reference-differences.json").read_text())
    assert differences["reference_sha256"]
    assert differences["difference_count"] == len(differences["differences"])
    assert differences["difference_count"] > 0
    assert differences["reference_compatible"] is False
    assert differences["schema_version"] == 4
    assert differences["representation_rule"] == packaging._representation_rule()
    assert differences["representation_rule"]["waives_difference"] is False
    counts = differences["value_or_type_representation_counts"]
    assert set(counts) == set(packaging.REPRESENTATION_CLASSES)
    rows = differences["differences"]
    assert sum(counts.values()) == sum(x["kind"] == "value_or_type" for x in rows)
    assert differences["missing_member_count"] == sum(
        x["kind"] in ("missing_key", "missing_item") for x in rows)
    assert all((x["kind"] == "value_or_type") is ("representation" in x) for x in rows)
    assert differences["missing_member_hash_rule"] == packaging._missing_member_hash_rule()
    absent = packaging._value_hash(None, present=False)
    for item in differences["differences"]:
        if item["kind"] in ("missing_key", "missing_item"):
            assert (item["reference_value_sha256"] == absent) is not item["reference_present"]
            assert (item["candidate_value_sha256"] == absent) is not item["candidate_present"]
    assert all("path" in item for item in differences["differences"])


def test_existing_file_is_rejected(packaging, tmp_path):
    output = tmp_path / "file"
    output.write_text("preserve")
    with pytest.raises(FileExistsError):
        packaging.prepare_bundle(output)
    assert output.read_text() == "preserve"


@pytest.mark.parametrize("error_type", [ValueError, KeyboardInterrupt])
def test_failed_generation_retains_inputs_and_partial_output(
        packaging, tmp_path, monkeypatch, error_type):
    """Expected bytes are supplied by the fixture; no native construction occurs."""
    original = error_type("injected generation failure")

    def fail(self, bundle, *, allow_validation_errors, revision_sources,
             starting_guess_lines=frozenset()):
        assert allow_validation_errors is False
        assert revision_sources is None
        assert starting_guess_lines == frozenset()
        (bundle / "partial.yml").write_bytes(b"partial: evidence\n")
        raise original

    monkeypatch.setattr(packaging.ModularModelGenerator, "_generate", fail)
    neighbor = tmp_path / "neighbor"
    neighbor.write_text("preserve")
    output = tmp_path / "output"
    with pytest.raises(error_type, match="injected") as caught:
        packaging.prepare_bundle(output)
    assert caught.value is original
    assert (output / "source/spec.yml").read_bytes() == packaging.SOURCE.read_bytes()
    assert not (output / "bundle").exists()
    assert (output / "failed-generation/partial.yml").read_bytes() == b"partial: evidence\n"
    failure = json.loads((output / "failure.json").read_bytes())
    assert failure == {"status": "failed", "phase": "generation",
                       "source_sha256": hashlib.sha256(packaging.SOURCE.read_bytes()).hexdigest()}
    assert neighbor.read_text() == "preserve"


def test_failed_validation_retains_complete_staging(packaging, tmp_path, monkeypatch):
    original = ValueError("injected validation failure")

    def fail(*args, **kwargs):
        raise original

    monkeypatch.setattr(packaging.ModularModelGenerator, "_run_post_validation", fail)
    output = tmp_path / "output"
    with pytest.raises(ValueError) as caught:
        packaging.prepare_bundle(output)
    assert caught.value is original
    assert not (output / "bundle").exists()
    assert (output / "failed-generation/master.yml").is_file()
    assert list((output / "failed-generation/includes").glob("*.yml"))
    assert json.loads((output / "failure.json").read_bytes())["phase"] == "generation"


def test_failed_staging_retention_preserves_original_error(packaging, tmp_path, monkeypatch):
    original = RuntimeError("injected generation failure")
    output = tmp_path / "output"

    def fail(self, bundle, **kwargs):
        diagnostic = output / "failed-generation"
        diagnostic.mkdir()
        (diagnostic / "keep.txt").write_bytes(b"existing evidence")
        (bundle / "partial.yml").write_bytes(b"partial evidence")
        raise original

    monkeypatch.setattr(packaging.ModularModelGenerator, "_generate", fail)
    with pytest.raises(RuntimeError) as caught:
        packaging.prepare_bundle(output)
    assert caught.value is original
    assert (output / "failed-generation/keep.txt").read_bytes() == b"existing evidence"
    assert not (output / "failed-generation/partial.yml").exists()
    assert any("staging could not be retained" in note for note in original.__notes__)
    assert (output / "failure.json").is_file()


def test_reference_diff_preserves_nested_missing_and_typed_values(packaging):
    before = {"General": {"a": [False, 2], "gone": 3}}
    after = {"General": {"a": [0], "added": 4}}
    differences = list(packaging._differences(before, after))
    assert {x["path"] for x in differences} == {
        "/General/a/0", "/General/a/1", "/General/gone", "/General/added",
    }
    assert all(x["reference_value_sha256"] != x["candidate_value_sha256"]
               for x in differences)


@pytest.mark.parametrize("reference,candidate,reference_present", [
    ({"General": {"ExplicitNull": None}}, {"General": {}}, True),
    ({"General": {}}, {"General": {"ExplicitNull": None}}, False),
])
def test_present_null_and_absent_mapping_member_have_distinct_hashes(
        packaging, reference, candidate, reference_present):
    difference, = list(packaging._differences(reference, candidate))
    null_sha256 = "74234e98afe7498fb5daf1f36ac2d78acc339464f950703b8c019892f982b90b"
    absent_sha256 = "feb0e82e6d4e278cde90a7ae8c85488c89227c452d53bb0384db99b02a2ebbab"
    assert difference["path"] == "/General/ExplicitNull"
    assert difference["kind"] == "missing_key"
    assert difference["reference_present"] is reference_present
    assert difference["candidate_present"] is not reference_present
    present_key = "reference_value_sha256" if reference_present else "candidate_value_sha256"
    absent_key = "candidate_value_sha256" if reference_present else "reference_value_sha256"
    assert difference[present_key] == null_sha256
    assert difference[absent_key] == absent_sha256
    assert difference[present_key] != difference[absent_key]


@pytest.mark.parametrize("reference,candidate,reference_present", [
    ([None], [], True),
    ([], [None], False),
])
def test_present_null_and_absent_list_item_have_distinct_hashes(
        packaging, reference, candidate, reference_present):
    difference, = list(packaging._differences(reference, candidate))
    null_sha256 = "74234e98afe7498fb5daf1f36ac2d78acc339464f950703b8c019892f982b90b"
    absent_sha256 = "feb0e82e6d4e278cde90a7ae8c85488c89227c452d53bb0384db99b02a2ebbab"
    assert difference["path"] == "/0"
    assert difference["kind"] == "missing_item"
    assert difference["reference_present"] is reference_present
    assert difference["candidate_present"] is not reference_present
    present_key = "reference_value_sha256" if reference_present else "candidate_value_sha256"
    absent_key = "candidate_value_sha256" if reference_present else "reference_value_sha256"
    assert difference[present_key] == null_sha256
    assert difference[absent_key] == absent_sha256
    assert difference[present_key] != difference[absent_key]


def test_missing_mapping_container_and_present_empty_mapping_share_disclosed_leaf_rows(
        packaging):
    reference = {"Section": {"Value": 1}}
    absent_container = list(packaging._differences(reference, {}))
    present_empty_mapping = list(packaging._differences(reference, {"Section": {}}))
    assert absent_container == present_empty_mapping
    assert absent_container == [{
        "path": "/Section/Value", "kind": "missing_key", "member_class": "unclassified",
        "reference_present": True, "candidate_present": False,
        "reference_value_sha256": packaging._value_hash(1),
        "candidate_value_sha256": packaging._value_hash(None, present=False),
    }]
    assert packaging._missing_member_hash_rule()["container_limit"] == {
        "id": "recursive-leaf-only-v2",
        "mapping_key_missing_nonempty_mapping_action": "recurse_with_empty_mapping",
        "mapping_key_missing_nonempty_mapping_container_row_emitted": False,
        "mapping_key_missing_nonempty_mapping_distinguishes_absent_from_empty": False,
        "mapping_key_missing_other_value_action": "hash_whole_value",
        "list_missing_member_action": "hash_whole_member",
        "list_missing_member_row_emitted": True,
    }


@pytest.mark.parametrize("reference,candidate,reference_present", [
    ([{"Value": 1}], [], True),
    ([], [{"Value": 1}], False),
])
def test_missing_list_mapping_member_hashes_whole_member(
        packaging, reference, candidate, reference_present):
    difference, = list(packaging._differences(reference, candidate))
    assert difference["path"] == "/0"
    assert difference["kind"] == "missing_item"
    assert difference["reference_present"] is reference_present
    assert difference["candidate_present"] is not reference_present
    present_key = "reference_value_sha256" if reference_present else "candidate_value_sha256"
    absent_key = "candidate_value_sha256" if reference_present else "reference_value_sha256"
    assert difference[present_key] == packaging._value_hash({"Value": 1})
    assert difference[absent_key] == packaging._value_hash(None, present=False)
    limit = packaging._missing_member_hash_rule()["container_limit"]
    assert limit["list_missing_member_action"] == "hash_whole_member"
    assert limit["list_missing_member_row_emitted"] is True


def test_missing_mapping_key_with_list_hashes_whole_value(packaging):
    difference, = list(packaging._differences({"Lines": [{"Name": "A"}]}, {}))
    assert difference == {
        "path": "/Lines", "kind": "missing_key", "member_class": "unclassified",
        "reference_present": True, "candidate_present": False,
        "reference_value_sha256": packaging._value_hash([{"Name": "A"}]),
        "candidate_value_sha256": packaging._value_hash(None, present=False),
    }
    assert packaging._missing_member_hash_rule()["container_limit"][
        "mapping_key_missing_other_value_action"] == "hash_whole_value"


def _bundle(tmp_path, master, includes):
    bundle = tmp_path / "bundle"
    bundle.mkdir()
    (bundle / "master.yml").write_text(master, encoding="utf-8")
    for name, text in includes.items():
        (bundle / name).write_text(text, encoding="utf-8")
    return bundle


def test_generated_sections_merge_explicit_include_records(packaging, tmp_path):
    bundle = _bundle(tmp_path, "- includefile: a.yml\n- includefile: b.yml\n",
                     {"a.yml": "General:\n  X: 1\n", "b.yml": "General:\n  Y: 2\nLines: []\n"})
    assert packaging._generated_sections(bundle) == {"General": {"X": 1, "Y": 2}, "Lines": []}


@pytest.mark.parametrize("master,includes", [
    # a duplicate key would otherwise hide the first assignment from the comparison
    ("- includefile: a.yml\n", {"a.yml": "General:\n  X: 1\n  X: 2\n"}),
    # include records name exactly one file and nothing else
    ("- includefile: a.yml\n  extra: 1\n", {"a.yml": "General: {}\n"}),
    ("- a.yml\n", {"a.yml": "General: {}\n"}),
    ("includefile: a.yml\n", {"a.yml": "General: {}\n"}),
    # a generated include is a direct section mapping, not a further include
    ("- includefile: a.yml\n", {"a.yml": "includefile: b.yml\n", "b.yml": "General: {}\n"}),
    ("- includefile: a.yml\n", {"a.yml": "- General\n"}),
    # paths stay inside the bundle
    ("- includefile: ../a.yml\n", {}),
])
def test_generated_sections_refuse_ambiguous_includes(packaging, tmp_path, master, includes):
    (tmp_path / "a.yml").write_text("General: {}\n", encoding="utf-8")
    bundle = _bundle(tmp_path, master, includes)
    with pytest.raises(ValueError):
        packaging._generated_sections(bundle)


@pytest.mark.parametrize("symbol,phase", [
    ("verify_manifest", "manifest_verification"),
    ("_reference_report", "reference_comparison"),
])
def test_failed_post_generation_retains_manifest_and_original_error(
        packaging, tmp_path, monkeypatch, symbol, phase):
    """Successful offline generation is retained when a later evidence step fails."""
    original = RuntimeError("injected evidence failure")

    def fail(*args):
        raise original

    monkeypatch.setattr(packaging, symbol, fail)
    output = tmp_path / "output"
    with pytest.raises(RuntimeError) as caught:
        packaging.prepare_bundle(output)
    assert caught.value is original
    assert (output / "manifest.json").is_file()
    assert (output / "bundle/master.yml").is_file()
    record = json.loads((output / "failure.json").read_bytes())
    assert record["status"] == "failed"
    assert record["phase"] == phase
    assert record["source_sha256"] == hashlib.sha256(
        (output / "source/spec.yml").read_bytes()).hexdigest()


def test_failed_metadata_creation_preserves_existing_evidence(packaging, tmp_path, monkeypatch):
    """A pre-existing failure record is retained byte for byte on name collision."""
    original = RuntimeError("injected generation failure")

    def fail(self, bundle, **kwargs):
        (bundle.parent / "failure.json").write_bytes(b"existing evidence")
        raise original

    monkeypatch.setattr(packaging.ModularModelGenerator, "generate", fail)
    output = tmp_path / "output"
    with pytest.raises(RuntimeError) as caught:
        packaging.prepare_bundle(output)
    assert caught.value is original
    assert (output / "failure.json").read_bytes() == b"existing evidence"
    assert any("metadata" in note for note in original.__notes__)


def test_source_copy_failure_records_unknown_digest(packaging, tmp_path, monkeypatch):
    """Failed copy cannot establish a digest; JSON null records that absence."""
    original = OSError("injected copy failure")

    def fail(*args):
        raise original

    monkeypatch.setattr(packaging.shutil, "copyfile", fail)
    output = tmp_path / "output"
    with pytest.raises(OSError) as caught:
        packaging.prepare_bundle(output)
    assert caught.value is original
    assert json.loads((output / "failure.json").read_bytes()) == {
        "status": "failed", "phase": "source_copy", "source_sha256": None,
    }


@pytest.mark.parametrize("reference,candidate,expected", [
    (4, 4.0, "equal_numeric_value"),
    (0.0, 0, "equal_numeric_value"),
    (-190, -190.0, "equal_numeric_value"),
    (True, "Yes", "boolean_yes_no_spelling"),
    ("No", False, "boolean_yes_no_spelling"),
    (None, "", "null_empty_string"),
    ("", None, "null_empty_string"),
    # Negative controls: value changes and near-misses stay unclassified.
    (4, 4.5, "unclassified"),
    (2**53 + 1, float(2**53), "unclassified"),
    (float("nan"), float("nan"), "unclassified"),
    (1, True, "unclassified"),
    (0, False, "unclassified"),
    (True, "No", "unclassified"),
    (False, "no", "unclassified"),
    (True, 1.0, "unclassified"),
    (None, "x", "unclassified"),
    (None, 0, "unclassified"),
    ("4", 4, "unclassified"),
])
def test_representation_classes(packaging, reference, candidate, expected):
    assert packaging._representation(reference, candidate) == expected


def test_representation_class_does_not_waive_difference(packaging):
    reference = {"General": {"Mass": 4, "Ramped": False, "Restart": None, "Depth": 100}}
    candidate = {"General": {"Mass": 4.0, "Ramped": "No", "Restart": "", "Depth": 101.0}}
    rows = {x["path"]: x for x in packaging._differences(reference, candidate)}
    assert {path: row["representation"] for path, row in rows.items()} == {
        "/General/Mass": "equal_numeric_value",
        "/General/Ramped": "boolean_yes_no_spelling",
        "/General/Restart": "null_empty_string",
        "/General/Depth": "unclassified",
    }
    # Every row is still reported as a difference with distinct value hashes.
    assert all(row["reference_value_sha256"] != row["candidate_value_sha256"]
               for row in rows.values())


@pytest.mark.parametrize("path", [
    "/General/DefaultViewMode", "/General/DefaultViewSize", "/General/DefaultViewCentre",
    "/General/DefaultViewAzimuth", "/General/DefaultViewElevation",
    "/Lines/0/ContactPen", "/Lines/0/DrawNodesAsDiscs", "/Lines/3/DrawShadedNodesAsSpheres",
])
@pytest.mark.parametrize("side", ["reference", "candidate"])
def test_missing_drawing_key_is_display_only(packaging, path, side):
    """Drawing keys from the OrcaFlex 'Drawing' data pages are reported, not blocking."""
    key = path.rsplit("/", 1)[1]
    if path.startswith("/Lines/"):
        index = int(path.split("/")[2])
        full = {"Lines": [{} for _ in range(4)]}
        full["Lines"][index][key] = 1
        empty = {"Lines": [{} for _ in range(4)]}
    else:
        full, empty = {"General": {key: 1}}, {"General": {}}
    args = (full, empty) if side == "reference" else (empty, full)
    row, = list(packaging._differences(*args))
    assert row["path"] == path
    assert row["kind"] == "missing_key"
    assert row["member_class"] == "display_only"
    assert row["reference_value_sha256"] != row["candidate_value_sha256"]


@pytest.mark.parametrize("reference,candidate,path", [
    # Physical input (wind speed profile with height): never display-only.
    ({"Environment": {"VerticalWindVariationFactor": None}}, {"Environment": {}},
     "/Environment/VerticalWindVariationFactor"),
    # Near-miss names, wrong section, nesting and list members stay unclassified.
    ({"General": {"DefaultViewAzimuthX": 1}}, {"General": {}}, "/General/DefaultViewAzimuthX"),
    ({"Environment": {"DefaultViewMode": 1}}, {"Environment": {}},
     "/Environment/DefaultViewMode"),
    ({"Lines": [{"ContactPenX": 1}]}, {"Lines": [{}]}, "/Lines/0/ContactPenX"),
    ({"Lines": {"x": {"ContactPen": 1}}}, {"Lines": {"x": {}}}, "/Lines/x/ContactPen"),
    ({"General": {"ContactPen": 1}}, {"General": {}}, "/General/ContactPen"),
    ({"Lines": [{"ContactPen": 1}]}, {"Lines": []}, "/Lines/0"),
])
def test_other_missing_members_stay_unclassified(packaging, reference, candidate, path):
    row, = list(packaging._differences(reference, candidate))
    assert row["path"] == path
    assert row["member_class"] == "unclassified"


def test_reference_rerun_counts_and_residuals(packaging, tmp_path):
    """Offline re-run against C07: only the wind profile factor is left unexplained."""
    root = packaging.prepare_bundle(tmp_path / "output").parent
    report = json.loads((root / "reference-differences.json").read_text())
    assert report["schema_version"] == 4
    assert report["difference_count"] == 56
    assert report["value_or_type_representation_counts"] == {
        "equal_numeric_value": 39, "boolean_yes_no_spelling": 7,
        "null_empty_string": 1, "unclassified": 0}
    assert report["missing_member_count"] == 9
    assert report["missing_member_class_counts"] == {"display_only": 8, "unclassified": 1}
    assert report["missing_member_rule"] == packaging._missing_member_rule()
    assert report["missing_member_rule"]["waives_difference"] is False
    assert report["residual_unclassified_paths"] == ["/Environment/VerticalWindVariationFactor"]
    assert report["reference_compatible"] is False
    assert report["engineering_parity"] is False
