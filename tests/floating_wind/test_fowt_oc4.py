"""Second reference case: NREL 5 MW on the OC4-DeepCwind semi-submersible.

Comparators: Robertson et al. (2014) NREL/TP-5000-60601 Tables 2-2, 4-6 and
Eq. (5-14)/(5-15), recorded in basis.yml, and the OpenFAST linearisation held
in OpenFAST/r-test (periods recorded in basis.yml by the extraction script).
"""
from __future__ import annotations

import copy
import hashlib
import importlib.util
import json
import os
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.floating_wind.fowt_static_checks import (
    equilibrium,
    model_from_spec,
    mooring_loads,
    mooring_stiffness,
    natural_periods,
)
from digitalmodel.floating_wind.oc4_orcaflex_spec import FOLDER, build_oc4_spec, load_sources
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.routers.fowt_router import FowtRouter
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.fowt import FowtSpec

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "docs" / "domains" / "orcaflex" / "examples" / "fowt" / "oc4-deepcwind"
COMMIT = "dd5feaaaa500ba7283140107806300d551cff0a7"


@pytest.fixture(scope="module")
def sources():
    return load_sources()


@pytest.fixture(scope="module")
def spec(sources):
    return build_oc4_spec(*sources)


@pytest.fixture(scope="module")
def checks(spec, sources):
    _, data = sources
    model = model_from_spec(spec)
    still = equilibrium(model)
    return {"model": model, "still": still,
            "undisplaced_stiffness": mooring_stiffness(model, np.zeros(6)),
            "natural": natural_periods(model, data, still["position"])}


def _leaves(node, path=()):
    if isinstance(node, dict):
        if "value" in node and "source" in node:
            yield path, node
            return
        for key, child in node.items():
            yield from _leaves(child, path + (key,))


def test_every_value_sourced(sources):
    basis, data = sources
    leaves = list(_leaves(basis)) + list(_leaves(data))
    assert len(leaves) >= 25
    for path, leaf in leaves:
        assert leaf.get("unit"), path
        assert "NREL/TP-5000-60601" in leaf["source"] or COMMIT in leaf["source"] \
            or "aggregation" in leaf["source"] or "NREL/CP-5000-61154" in leaf["source"], path


def test_oc4_published_source_locations(sources):
    published = sources[0]["published"]
    assert "printed pages 12, 25" in published["hydrostatic_stiffness"]["source"]
    spectra = published["natural_frequencies_text"]["source"]
    assert "cases 2.6 and 3.7" in spectra
    assert "banded white noise" in spectra


def test_components_sum_to_system(sources):
    basis, _ = sources
    parts = basis["system"]["components"]
    assert sum(p["mass"] for p in parts) == pytest.approx(basis["system"]["mass"]["value"])
    assert all(p["source"] for p in parts)


def test_tower_integration_against_report_table_2_2(sources):
    basis, _ = sources
    tower = next(p for p in basis["system"]["components"] if p["name"] == "tower")
    assert tower["mass"] == pytest.approx(249718.0, rel=1e-4)
    assert tower["centre"][2] == pytest.approx(43.4, rel=0.01)


def test_spec_validates_generates_and_matches_committed(spec, tmp_path):
    ProjectInputSpec(**copy.deepcopy(spec))
    ModularModelGenerator.from_spec(ProjectInputSpec(**copy.deepcopy(spec))).generate(tmp_path)
    assert (tmp_path / "master.yml").exists()
    committed = yaml.safe_load((EXAMPLE / "spec.yml").read_text(encoding="utf-8"))
    assert committed == spec


def test_unpublished_breaking_load_left_empty(spec):
    routed = FowtRouter().route(FowtSpec(**spec["fowt"]))
    assert routed["line_types"][0]["properties"]["AllowableTension"] is None


def test_still_water_balanced(checks):
    q = checks["still"]["position"]
    assert abs(q[2]) < 0.01 and abs(np.degrees(q[4])) < 0.2


MOORING = [((0, 0), 7.08e4, 0.03), ((2, 2), 1.91e4, 0.03), ((4, 4), 8.73e7, 0.03),
           ((5, 5), 1.17e8, 0.03), ((0, 4), -1.08e5, 0.05)]


@pytest.mark.parametrize("index,published,tolerance", MOORING)
def test_mooring_stiffness_against_report_eq_5_15(checks, index, published, tolerance):
    assert checks["undisplaced_stiffness"][index] == pytest.approx(published, rel=tolerance)


def test_mooring_vertical_preload_against_report_eq_5_14(checks):
    load, _ = mooring_loads(checks["model"], np.zeros(6))
    assert load[2] == pytest.approx(-1.839e6, rel=0.03)


def test_oc4_comparisons_use_undisplaced_platform(tmp_path, monkeypatch, checks):
    # Robertson et al., 60601 p. 28, Eqs. (5-14) and (5-15).
    from scripts.fowt import run_oc4_checks

    monkeypatch.setattr(run_oc4_checks, "FOLDER", tmp_path)
    run_oc4_checks.main()
    load, _ = mooring_loads(checks["model"], np.zeros(6))
    k = checks["undisplaced_stiffness"]
    for folder in (tmp_path, EXAMPLE):
        results = json.loads((folder / "results.json").read_text(encoding="utf-8"))
        rows = [c["computed"] for c in results["comparisons"] if c["quantity"].startswith("Mooring")]
        assert rows == pytest.approx([load[2], *(k[i] for i, _, _ in MOORING)])
        assert results["mooring_stiffness"][0][4] == pytest.approx(-103184, abs=1)
        assert results["natural_periods"] == pytest.approx(checks["natural"]["periods"])


@pytest.mark.parametrize("mode,tolerance", [("surge", 0.10), ("heave", 0.05),
                                            ("pitch", 0.05), ("yaw", 0.10)])
def test_periods_against_openfast_linearisation(checks, sources, mode, tolerance):
    basis, _ = sources
    lin = basis["comparators"]["openfast_linearisation_periods"]["value"][mode]
    assert checks["natural"]["periods"][mode] == pytest.approx(lin, rel=tolerance)


def test_surge_period_sensitivity_to_infinite_frequency_added_mass(checks, sources):
    """Added-mass substitution tests sensitivity, not the cause of the discrepancy."""
    basis, data = sources
    lin = basis["comparators"]["openfast_linearisation_periods"]["value"]["surge"]
    inf = natural_periods(checks["model"], data, checks["still"]["position"],
                          infinite_frequency_added_mass=True)["periods"]["surge"]
    assert inf == pytest.approx(lin, rel=0.01)
    assert checks["natural"]["periods"]["surge"] > lin * 1.05


def test_committed_results_reproduce(checks):
    committed = json.loads((EXAMPLE / "results.json").read_text(encoding="utf-8"))
    assert committed["natural_periods"]["pitch"] == pytest.approx(
        checks["natural"]["periods"]["pitch"], rel=1e-6)
    assert all(c["within_tolerance"] for c in committed["comparisons"])
    assert all(v["inside_band"] for v in committed["phase_ii_text_frequencies"].values())


@pytest.mark.skipif(not os.environ.get("DIGITALMODEL_OC4_RAW"),
                    reason="raw r-test files not present; set DIGITALMODEL_OC4_RAW")
def test_extraction_reproduces_committed_files(tmp_path):
    script = ROOT / "scripts" / "fowt" / "extract_oc4_generator_data.py"
    module_spec = importlib.util.spec_from_file_location("extract_oc4", script)
    module = importlib.util.module_from_spec(module_spec)
    module_spec.loader.exec_module(module)
    module.main(["x", os.environ["DIGITALMODEL_OC4_RAW"], str(tmp_path)])
    for name in ("basis.yml", "generator_data.yml"):
        assert (tmp_path / name).read_bytes() == (FOLDER / name).read_bytes(), name


def _package_writer(name):
    script = ROOT / "scripts" / "fowt" / "write_oc4_run_packages.py"
    module_spec = importlib.util.spec_from_file_location(name, script)
    module = importlib.util.module_from_spec(module_spec)
    module_spec.loader.exec_module(module)
    return module


@pytest.fixture(scope="module")
def written_packages(tmp_path_factory):
    """One first write of the run packages, shared by the two tests below (PRO-133).

    The rerun test regenerates over a copy of it, so it still starts from the
    files a first write leaves.
    """
    out = tmp_path_factory.mktemp("oc4-packages") / "first"
    assert _package_writer("oc4_packages").main(["x", str(out)]) == 0
    return out


def test_run_packages_written(written_packages):
    """Licensed-run packages: statics plus four decays, each loadable spec and run.md."""
    tmp_path = written_packages
    index = json.loads((tmp_path / "index.json").read_text(encoding="utf-8"))
    names = [case["case"] for case in index["cases"]]
    assert names == ["LC0_statics", "LC1_surge_decay", "LC2_heave_decay", "LC3_pitch_decay",
                     "LC6_yaw_decay"]
    yaw = yaml.safe_load((tmp_path / "LC6_yaw_decay" / "spec.yml").read_text(encoding="utf-8"))
    assert yaw["fowt"]["hull"]["initial_orientation"][2] == 8.0
    assert yaw["fowt"]["hull"]["included_in_statics"] == "None"
    for name in names:
        FowtSpec(**yaml.safe_load((tmp_path / name / "spec.yml").read_text(encoding="utf-8"))["fowt"])
        assert (tmp_path / name / "model" / "master.yml").exists()
        text = (tmp_path / name / "run.md").read_text(encoding="utf-8")
        assert "validated" in text and "Expected" in text
    surge = (tmp_path / "LC1_surge_decay" / "run.md").read_text(encoding="utf-8")
    assert "106.89 s" in surge and "10 %" in surge
    # The README leaves the surge difference unexplained; the package must not promise a cause.
    assert "explains" not in surge and "not established" in surge


def test_source_note_states_table_5_1_departures(spec):
    """Seabed drag and line structural damping (Table 5-1) are not modelled; say so."""
    note = spec["fowt"]["source_note"]
    assert "seabed drag coefficient 1.0 is not modelled" in note
    assert "2 % stiffness-proportional structural damping is not modelled" in note
    assert "Poisson ratio 0.5 is an assumption" in note


def test_mooring_comparators_cite_printed_page_28():
    """Eqs. (5-14) and (5-15) are on printed page 28 of the definition report."""
    committed = json.loads((EXAMPLE / "results.json").read_text(encoding="utf-8"))
    cited = [c["comparator_source"] for c in committed["comparisons"]
             if "(5-14)" in c["comparator_source"]]
    assert len(cited) == 6
    assert all(source.endswith("printed page 28") for source in cited)


@pytest.mark.parametrize("existing", ["user", "edited", "symlink"])
def test_oc4_protects_index_before_case_writes(tmp_path, written_packages, existing, monkeypatch):
    module = _package_writer("oc4_index")
    out = tmp_path / "out"
    index = out / "index.json"
    notes = b'{"user_run_notes":"keep"}'
    if existing == "user":
        out.mkdir()
        index.write_bytes(notes)
    else:
        shutil.copytree(written_packages, out)
        if existing == "edited":
            index.write_bytes(notes)
        else:
            target = tmp_path / "target"
            index.rename(target)
            index.symlink_to(target)
    original = index.read_bytes()
    monkeypatch.setattr(module, "prepare_case_folder", lambda _: pytest.fail("case write"))
    with pytest.raises(FileExistsError, match="index.json"):
        module.main(["x", str(out)])
    assert index.read_bytes() == original


@pytest.mark.parametrize("filename", ["index.json", ".oc4-index.sha256"])
def test_oc4_edit_after_second_read_survives(tmp_path, written_packages, monkeypatch, filename):
    module = _package_writer("oc4_concurrent_edit")
    out = shutil.copytree(written_packages, tmp_path / "packages")
    monkeypatch.setattr(module, "COMMIT", "changed-reference")
    target = out / filename
    notes = b'{"user_run_notes":"keep"}'
    read = Path.read_bytes
    reads = 0

    def save_after_read(path):
        nonlocal reads
        content = read(path)
        if path == target:
            reads += 1
            if reads == 2:
                target.write_bytes(notes)
        return content

    monkeypatch.setattr(Path, "read_bytes", save_after_read)
    with pytest.raises(FileExistsError, match="index.json"):
        module.main(["x", str(out)])
    assert reads >= 2
    for name in ("index.json", ".oc4-index.sha256"):
        expected = notes if name == filename else read(written_packages / name)
        assert read(out / name) == expected


def test_oc4_receipt_created_during_publication_wins(tmp_path, written_packages, monkeypatch):
    module = _package_writer("oc4_receipt_race")
    out = shutil.copytree(written_packages, tmp_path / "packages")
    monkeypatch.setattr(module, "COMMIT", "changed-reference")
    receipt = out / ".oc4-index.sha256"
    link = os.link

    def competing_save(src, dst, **kwargs):
        if Path(dst) == receipt and not receipt.exists():
            receipt.write_bytes(b"other writer")
        return link(src, dst, **kwargs)

    monkeypatch.setattr(os, "link", competing_save)
    with pytest.raises(FileExistsError):
        module.main(["x", str(out)])
    assert receipt.read_bytes() == b"other writer"
    assert (out / "index.json").read_bytes() == (written_packages / "index.json").read_bytes()
    backup, = out.glob(".oc4-previous-*/.oc4-index.sha256")
    assert backup.read_bytes() == (written_packages / receipt.name).read_bytes()


def test_oc4_changed_index_preserves_open_files(tmp_path, written_packages, monkeypatch):
    module = _package_writer("oc4_changed")
    out = shutil.copytree(written_packages, tmp_path / "packages")
    monkeypatch.setattr(module, "COMMIT", "changed-reference")
    index = out / "index.json"
    receipt = out / ".oc4-index.sha256"
    if os.name == "nt":
        # An ordinary Windows handle prevents replacement of the index pair.
        with index.open("ab"):
            with pytest.raises(PermissionError, match="rerun"):
                module.main(["x", str(out)])
        assert index.read_bytes() == (written_packages / index.name).read_bytes()
        assert not list(out.glob(".oc4-previous-*"))
        assert module.main(["x", str(out)]) == 0
        return
    with index.open("ab") as editor:
        assert module.main(["x", str(out)]) == 0
        editor.write(b"late save")
    content = index.read_bytes()
    assert json.loads(content)["reference_commit"] == module.COMMIT
    assert receipt.read_bytes() == hashlib.sha256(content).hexdigest().encode("ascii")
    backups = list(out.glob(".oc4-previous-*/index.json"))
    assert len(backups) == 1
    assert backups[0].read_bytes() == (written_packages / index.name).read_bytes() + b"late save"
    old_receipt = backups[0].parent / receipt.name
    assert old_receipt.read_bytes() == (written_packages / receipt.name).read_bytes()


@pytest.mark.parametrize("filename", ["index.json", ".oc4-index.sha256"])
def test_oc4_file_held_open_keeps_originals_and_asks_for_rerun(
        tmp_path, written_packages, monkeypatch, filename):
    """Windows refuses to rename a file another program holds open (WinError 32)."""
    module = _package_writer("oc4_held_open")
    out = shutil.copytree(written_packages, tmp_path / "packages")
    monkeypatch.setattr(module, "COMMIT", "changed-reference")
    # LIN captures COMMIT at import time. Simulate a new writer revision.
    monkeypatch.setattr(module, "LIN", f"OpenFAST linearisation, OpenFAST/r-test {module.COMMIT[:7]}")
    run = out / "LC1_surge_decay" / "run.md"
    assert module.LIN not in run.read_text(encoding="utf-8")
    held = out / filename
    rename = Path.rename

    def sharing_violation(path, target):
        if path == held:
            raise PermissionError(13, "The process cannot access the file", str(path))
        return rename(path, target)

    monkeypatch.setattr(Path, "rename", sharing_violation)
    with pytest.raises(module.IndexInUseError) as error:
        module.main(["x", str(out)])
    assert module.LIN in run.read_text(encoding="utf-8")
    for name in ("index.json", ".oc4-index.sha256"):
        assert (out / name).read_bytes() == (written_packages / name).read_bytes()
    message = str(error.value)
    assert "index.json and .oc4-index.sha256 were not replaced" in message
    assert "Case folders may already be updated" in message
    assert "Close both files and rerun the writer before using the package" in message
    assert not list(out.glob(".oc4-previous-*")) and not list(out.glob(".oc4-stage-*"))
    monkeypatch.setattr(Path, "rename", rename)
    assert module.main(["x", str(out)]) == 0
    content = (out / "index.json").read_bytes()
    assert json.loads(content)["reference_commit"] == "changed-reference"
    assert (out / ".oc4-index.sha256").read_bytes() == hashlib.sha256(content).hexdigest().encode()


@pytest.mark.parametrize("position", [0, 1])
def test_oc4_requires_text_arguments(tmp_path, monkeypatch, position):
    module = _package_writer("oc4_arguments")
    monkeypatch.setattr(module, "_check_index", lambda *_: pytest.fail("accessed output"))
    for invalid in (True, np.bool_(False), np.ma.masked, np.nan, None, np.int64(1),
                    np.uint32(1), np.timedelta64(1, "s"), np.datetime64("NaT"),
                    1j, np.full((3, 1), np.nan), "", "bad\0path"):
        argv = ["x", str(tmp_path)]
        argv[position] = invalid
        with pytest.raises(ValueError, match="argv"):
            module.main(argv)


def test_run_package_rerun_keeps_saved_results(tmp_path, written_packages):
    """A rerun must never delete files the writer did not produce (e.g. .sim results)."""
    module = _package_writer("oc4_packages_rerun")
    tmp_path = tmp_path / "packages"
    shutil.copytree(written_packages, tmp_path)  # the folders a first write leaves
    master = tmp_path / "LC1_surge_decay" / "model" / "master.yml"
    first = master.read_bytes()
    assert module.main(["x", str(tmp_path)]) == 0  # untouched packages regenerate
    assert master.read_bytes() == first
    saved = tmp_path / "LC1_surge_decay" / "model" / "LC1_surge_decay.sim"
    saved.write_bytes(b"solver results")
    with pytest.raises(FileExistsError, match="LC1_surge_decay.sim"):
        module.main(["x", str(tmp_path)])
    assert saved.read_bytes() == b"solver results"
    assert master.read_bytes() == first


def _extraction_module():
    script = ROOT / "scripts" / "fowt" / "extract_oc4_generator_data.py"
    module_spec = importlib.util.spec_from_file_location("extract_oc4_precision", script)
    module = importlib.util.module_from_spec(module_spec)
    module_spec.loader.exec_module(module)
    return module


def test_linearisation_values_are_serialised_at_documented_precision():
    """Eigensolver round-off (about 3e-12 relative between numerical environments)
    must not change the committed bytes: the twelve linearisation-derived values
    are held at LINEARISATION_SIGNIFICANT_FIGURES and are not near a rounding edge."""
    module = _extraction_module()
    digits = module.LINEARISATION_SIGNIFICANT_FIGURES
    assert digits == 9
    basis = yaml.safe_load((FOLDER / "basis.yml").read_text(encoding="utf-8"))
    comparators = basis["comparators"]
    values = [v for key in ("openfast_linearisation_periods", "openfast_linearisation_damping")
              for v in comparators[key]["value"].values()]
    assert len(values) == 12
    for v in values:
        assert module.canonical(v) == v
        for factor in (1 - 3e-12, 1 + 3e-12, 1 - 1e-11, 1 + 1e-11):
            assert module.canonical(v * factor) == v


def test_extraction_pins_recorded_source_digests():
    """The extractor carries fixed expected digests, equal to the recorded ones."""
    module = _extraction_module()
    recorded = yaml.safe_load(
        (FOLDER / "generator_data.yml").read_text(encoding="utf-8"))["source_sha256"]
    assert set(module.EXPECTED_SHA256) == set(module.FILES)
    assert {module.FILES[k]: v for k, v in module.EXPECTED_SHA256.items()} == recorded


def test_extraction_rejects_unpinned_source_before_parsing(tmp_path):
    """Bytes that differ from the pinned revision are refused before any parse."""
    module = _extraction_module()
    for path in module.FILES.values():
        (tmp_path / Path(path).name).write_bytes(b"not the pinned r-test file\n")
    with pytest.raises(ValueError, match="source digest mismatch"):
        module.build(tmp_path)


@pytest.mark.skipif(not os.environ.get("DIGITALMODEL_OC4_RAW"),
                    reason="raw r-test files not present; set DIGITALMODEL_OC4_RAW")
def test_extraction_rejects_altered_reference_volume(tmp_path):
    """PtfmVol0 changed from 13,917 to 14,017 m3 in an otherwise pinned set."""
    import shutil

    module = _extraction_module()
    raw = Path(os.environ["DIGITALMODEL_OC4_RAW"])
    for path in module.FILES.values():
        shutil.copyfile(raw / Path(path).name, tmp_path / Path(path).name)
    module.build(tmp_path)  # the pinned set is accepted
    hydrodyn = tmp_path / Path(module.FILES["hydrodyn"]).name
    original = hydrodyn.read_bytes()
    assert original.count(b"13917") == 1
    hydrodyn.write_bytes(original.replace(b"13917", b"14017"))
    with pytest.raises(ValueError, match=f"source digest mismatch: {hydrodyn.name}"):
        module.build(tmp_path)


@pytest.mark.parametrize("infinite", [False, True])
def test_periods_refuse_spec_added_mass_unlike_the_data(spec, sources, infinite):
    """Both period variants check the emitted spec radiation against the data."""
    _, data = sources
    perturbed = copy.deepcopy(spec)
    for entry in perturbed["fowt"]["hull"]["radiation"]:
        entry["added_mass"] = [[4.0 * v for v in row] for row in entry["added_mass"]]
    model = model_from_spec(perturbed)
    with pytest.raises(ValueError, match="added mass differs"):
        natural_periods(model, data, np.zeros(6), infinite_frequency_added_mass=infinite)
