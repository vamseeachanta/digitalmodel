"""#4962, second part: one manifest layout, one merge rule per question, no file
picked by chance, and no incomplete model reported as converted."""

import hashlib
import json
import zipfile
from copy import deepcopy
from types import SimpleNamespace

import pytest
import yaml

pytest.importorskip("bs4")

from digitalmodel.solvers.orcaflex import template_generator
from digitalmodel.solvers.orcaflex.examples_integration import manifest as manifests
from digitalmodel.solvers.orcaflex.examples_integration.downloader import (
    OrcaflexExampleDownloader,
)
from digitalmodel.solvers.orcaflex.examples_integration.enhanced_downloader import (
    EnhancedOrcaflexDownloader,
)
from digitalmodel.solvers.orcaflex.format_converter.modular_to_single import (
    ModularToSingleConverter,
)
from digitalmodel.solvers.orcaflex.library_generator import csv_row_to_buoy_type
from digitalmodel.solvers.orcaflex.model_merge import (
    merge_include,
    merge_named_objects,
    merge_variation,
)
from digitalmodel.solvers.orcaflex.modular_generator.merge import merge_named_lists

# --- one manifest -----------------------------------------------------------

ZIP_INFO = {"category_code": "A01", "category_letter": "A", "source_letter": "A",
            "filename": "A01.zip", "description": "Risers", "url": "u", "size_mb": 0.1}


def _zip(tmp_path, code):
    path = tmp_path / f"{code}.zip"
    with zipfile.ZipFile(path, "w") as archive:
        archive.writestr("folder/model.dat", f"content of {code}")
    return path


def test_downloaders_write_one_layout(tmp_path):
    response = SimpleNamespace(content=b"direct")
    direct = OrcaflexExampleDownloader(base_dir=tmp_path)
    direct._download_with_retry = lambda url: response
    assert direct.download_example(
        {"name": "x", "url": "https://example.com/x.dat", "category": "B02", "file_type": "dat"})
    EnhancedOrcaflexDownloader(base_dir=tmp_path).extract_zip_file(_zip(tmp_path, "A01"), ZIP_INFO)

    examples = OrcaflexExampleDownloader(base_dir=tmp_path).manifest["examples"]
    assert sorted(examples) == ["A01/model.dat", "B02/x.dat"]
    assert {tuple(entry) for entry in examples.values()} == {manifests.EXAMPLE_FIELDS}
    assert examples["A01/model.dat"]["checksum"] == hashlib.md5(b"content of A01").hexdigest()
    assert examples["A01/model.dat"]["size"] == len("content of A01")
    assert len(list(tmp_path.rglob("*manifest.json"))) == 1


def test_older_layouts_are_read_and_missing_values_are_none(tmp_path):
    (tmp_path / manifests.LEGACY_MANIFEST_NAME).write_text(json.dumps({
        "letter_categories": {"A": {"url": "u"}},
        "examples": {"a.dat": {"category": "A01", "extracted_path": "raw/A01/a.dat", "extracted": "t"}}}))
    (tmp_path / manifests.MANIFEST_NAME).write_text(json.dumps({
        "examples": {"b.dat": {"category": "B01", "path": "raw/B01/b.dat", "checksum": "c", "size": 5}}}))
    loaded = manifests.load_manifest(tmp_path)
    a, b = loaded["examples"]["a.dat"], loaded["examples"]["b.dat"]
    assert (a["path"], a["downloaded"], a["checksum"], a["size"]) == ("raw/A01/a.dat", "t", None, None)
    assert (b["path"], b["size"]) == ("raw/B01/b.dat", 5)
    assert loaded["letter_categories"] and loaded["zip_files"] == {}
    assert manifests.category_and_name("a.dat", a) == ("A01", "a.dat")
    assert manifests.category_and_name("A01/a.dat", {}) == ("A01", "a.dat")


def test_file_without_a_checksum_is_not_called_valid(tmp_path):
    downloader = OrcaflexExampleDownloader(base_dir=tmp_path)
    (tmp_path / "raw/a.dat").write_bytes(b"x")
    downloader.manifest["examples"]["a.dat"] = {"path": "raw/a.dat", "checksum": None}
    result = downloader.verify_downloads()
    assert (result["valid"], result["not_checked"]) == ([], ["a.dat"])
    assert "Not checked: 1" in downloader.generate_download_report()


# --- merge rules --------------------------------------------------------------


def test_the_two_rules_differ_only_for_lists():
    base = {"General": {"a": 1, "b": 2}, "Lines": [{"Name": "L1", "x": 1}, {"Name": "L2"}], "n": 1}
    change = {"General": {"b": 3}, "Lines": [{"Name": "L1", "y": 2}, {"Name": "L3"}], "n": 2}
    before = deepcopy((base, change))
    assert merge_include(base, change)["Lines"] == base["Lines"] + change["Lines"]
    varied = merge_variation(base, change)
    assert varied["Lines"] == [{"Name": "L1", "y": 2}, {"Name": "L2"}, {"Name": "L3"}]
    for merged in (merge_include(base, change), varied):
        assert merged["General"] == {"a": 1, "b": 3} and merged["n"] == 2
    varied["Lines"][1]["z"] = 9
    assert (base, change) == before


def test_object_given_twice_in_a_variation_is_refused():
    with pytest.raises(ValueError, match="given twice"):
        merge_named_objects([{"Name": "A"}], [{"Name": "A", "x": 1}, {"Name": "A", "x": 2}])
    assert merge_named_lists is merge_named_objects


# --- template selection -------------------------------------------------------


@pytest.fixture
def template(tmp_path):
    root = tmp_path / "templates/moorings/buoy_hybrid"
    for folder, names in (("base", ["b_base", "a_base"]), ("variations", ["deep", "deep_2000m", "shallow"])):
        (root / folder).mkdir(parents=True)
        for name in names:
            (root / folder / f"{name}.yml").write_text(yaml.dump({folder: name}))

    def generate(*extra):
        output = tmp_path / "out.yml"
        output.unlink(missing_ok=True)
        code = template_generator.main([
            "generate", "--templates-dir", str(tmp_path / "templates"),
            "--template", "buoy_hybrid", "--output", str(output), *extra])
        return code, yaml.safe_load(output.read_text()) if output.exists() else None

    generate.root = root
    return generate


def test_exact_name_is_used_even_when_it_is_part_of_another(template):
    assert template("--base", "a_base", "--variation", "deep") == (
        0, {"base": "a_base", "variations": "deep"})


def test_part_of_a_name_works_only_when_one_file_has_it(template, capsys):
    assert template("--base", "a_base", "--variation", "shal")[1]["variations"] == "shallow"
    assert template("--base", "a_base", "--variation", "ee") == (1, None)
    assert "matches several variations" in capsys.readouterr().out


@pytest.mark.parametrize("extra", [("--variation", "deep"), ("--base", "a_base"),
                                   ("--base", "a_base", "--variation", "none")])
def test_several_choices_are_listed_not_picked(template, capsys, extra):
    assert template(*extra) == (1, None)
    assert "Error: buoy_hybrid" in capsys.readouterr().out


def test_only_base_and_variation_need_no_name(template):
    (template.root / "base/b_base.yml").unlink()
    for name in ("deep", "deep_2000m"):
        (template.root / f"variations/{name}.yml").unlink()
    assert template() == (0, {"base": "a_base", "variations": "shallow"})


# --- incomplete model, inertia coefficient ------------------------------------


@pytest.mark.parametrize("content", [None, "# nothing\n"])
def test_missing_or_empty_include_writes_no_model(tmp_path, content):
    (tmp_path / "good.yml").write_text("General: {UnitsSystem: SI}\n")
    if content:
        (tmp_path / "bad.yml").write_text(content)
    master = tmp_path / "master.yml"
    master.write_text("- includefile: good.yml\n- includefile: bad.yml\n")
    report = ModularToSingleConverter().convert(source=master, target=tmp_path / "out.yml")
    assert not report.success and any("bad.yml" in w for w in report.warnings)
    assert not (tmp_path / "out.yml").exists()


BUOY = {"Mass_te": "100", "Diameter_m": "10", "Height_m": "4", "Cd": "0.8",
        "Cd_Axial": "1.1", "Ca_Axial": "0.9"}


@pytest.mark.parametrize("columns", [{"Cm": "1.8"}, {"Ca_Normal": "0.8"},
                                     {"Ca_Normal": "0.8", "Cm": "1.8"}])
def test_inertia_coefficient_is_one_plus_added_mass(columns):
    cylinder = csv_row_to_buoy_type({**BUOY, **columns})["Cylinders"][0]
    assert cylinder["AddedMassForceCoefficient"] == pytest.approx([0.8, 0.9])


@pytest.mark.parametrize("columns, message", [
    ({"Cm": "0.8"}, "negative added mass"), ({"Cm": "2.0", "Ca_Normal": "0.8"}, "disagree"),
    ({}, "Ca_Normal")])
def test_impossible_or_conflicting_coefficients_are_refused(columns, message):
    with pytest.raises(ValueError, match=message):
        csv_row_to_buoy_type({**BUOY, **columns})


def test_duplicate_members_preserve_models(tmp_path):
    path = tmp_path / "A01.zip"
    with zipfile.ZipFile(path, "w") as archive:
        archive.writestr("calm/case.yml", "WaveHeight: 0")
        archive.writestr("storm/case.yml", "WaveHeight: 6")
    downloader = EnhancedOrcaflexDownloader(tmp_path)
    assert not downloader.extract_zip_file(path, ZIP_INFO)
    assert not list(tmp_path.rglob("case.yml"))
    assert not downloader.manifest["examples"]


@pytest.mark.parametrize("mode", ["download_all_examples", "download_smallest_example"])
def test_empty_archive(tmp_path, monkeypatch, mode):
    from digitalmodel.solvers.orcaflex.examples_integration import download_all_examples as cli

    path = tmp_path / "A01.zip"
    with zipfile.ZipFile(path, "w"):
        pass
    downloader = EnhancedOrcaflexDownloader(tmp_path)
    downloader.parse_examples_page = lambda: [ZIP_INFO]
    downloader.download_zip_file = lambda info: path
    monkeypatch.setattr(cli, "EnhancedOrcaflexDownloader", lambda: downloader)
    assert getattr(cli, mode)() is False


def test_crc_failure(tmp_path):
    path = tmp_path / "A01.zip"
    with zipfile.ZipFile(path, "w") as archive:
        archive.writestr("first.dat", "good")
        archive.writestr("last.dat", "original")
    path.write_bytes(path.read_bytes().replace(b"original", b"modified"))
    downloader = EnhancedOrcaflexDownloader(tmp_path)
    downloader.parse_examples_page = lambda: [ZIP_INFO]
    downloader.download_zip_file = lambda info: path
    assert downloader.download_all_examples() == (0, 1)
    assert not list(tmp_path.rglob("last.dat"))


def test_empty_download_retry(tmp_path):
    downloader = OrcaflexExampleDownloader(tmp_path)
    example = {"url": "https://example.org/case.dat", "category": "A01"}
    response = SimpleNamespace(content=b"")
    downloader._download_with_retry = lambda url: response
    assert not downloader.download_example(example)
    path = tmp_path / "raw/A01/case.dat"
    path.touch()
    manifests.record_example(downloader.manifest, tmp_path, path, category="A01")
    assert downloader.verify_downloads()["corrupted"] == ["A01/case.dat"]
    response.content = b"model"
    assert downloader.download_example(example)
    assert path.read_bytes() == b"model"
