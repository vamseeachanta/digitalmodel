"""Each spectrum caller names the band convention it uses (#9110).

``hydrodynamics.wave_spectra`` scales the sampled band to m0 = Hs^2/16
("band"). OrcaWave keeps analytic amplitudes by default ("analytic").
Its synthetic ``heuristic_two_peak`` and deprecated alias ``torsethaugen``
rescale the band when the unscaled m0 exceeds 1e-30 m².
A caller states its convention with ``# Spectrum normalisation (#9110): <convention>``.
For callers in DEFERRED, a published report or atlas binds the source bytes.
The same marker heads a Markdown file beside each pinned caller.

The scan checks static generator imports and qualified references in src/
and examples/. Mixed imports and the runtime dispatcher can use both
conventions, so neither can pass as a single-convention caller.
"""

import ast
import hashlib
import json
import re
from pathlib import Path

import pytest

from digitalmodel.orcawave import wave_spectrum

ROOT = Path(__file__).resolve().parents[2]
MARKER = re.compile(r"^\s*# Spectrum normalisation \(#9110\): (\w+)\b", re.M)

BAND_MODULE = "digitalmodel.hydrodynamics.wave_spectra"
ORCA_PACKAGE = "digitalmodel.orcawave"
ORCA_MODULE = f"{ORCA_PACKAGE}.wave_spectrum"
ANALYTIC_GENERATORS = {
    "jonswap", "pierson_moskowitz", "bretschneider", "issc_spectrum", "ochi_hubble",
}
# The libraries themselves and the packages that only re-export them.
NOT_CALLERS = {
    "src/digitalmodel/hydrodynamics/wave_spectra.py",
    "src/digitalmodel/hydrodynamics/__init__.py",
    "src/digitalmodel/orcawave/wave_spectrum.py",
    "src/digitalmodel/orcawave/__init__.py",
}

BAND_CALLERS = (
    "examples/domains/fpso/fpso_mooring_analysis.py",
    "src/digitalmodel/hydrodynamics/cli.py",
    "src/digitalmodel/hydrodynamics/seakeeping.py",
    "src/digitalmodel/hydrodynamics/wave_spectrum/workflow.py",
    "src/digitalmodel/marine_ops/batch_envelope.py",
    "src/digitalmodel/marine_ops/marine_analysis/profiling/profile_modules.py",
    "src/digitalmodel/marine_ops/marine_analysis/visualization/integration_charts.py",
    "src/digitalmodel/marine_ops/operation_envelope.py",
    "src/digitalmodel/marine_ops/w2w_gangway/operability.py",
    "src/digitalmodel/parametric/generate.py",
    "src/digitalmodel/rao_spectral_fatigue/workflow.py",
    "src/digitalmodel/structural/fatigue/scatter_fatigue.py",
)
# Band callers whose raw bytes a published record pins: an atlas provenance
# entry, or a module report whose reviewed source revision must hold them.
# Even a comment line breaks that record, so the line is added when the
# record is next rebuilt. Value: (convention, pinning file).
DEFERRED = {
    "src/digitalmodel/hydrodynamics/added_resistance/spectra.py":
        ("band", "docs/reports/modules/added_resistance/manifest.json"),
    "src/digitalmodel/hydrodynamics/hull_library/catalog.py":
        ("band", "docs/reports/modules/hull_library/manifest.json"),
    "src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/fpso_full_workflow.py":
        ("band", "atlases/historical-provenance.json"),
}
EXPECTED = {path: "band" for path in BAND_CALLERS}


def _resolve(path: str, node: ast.ImportFrom) -> str:
    """Absolute module name of a ``from ... import`` statement."""
    if not node.level:
        return node.module or ""
    parts = Path(path).with_suffix("").parts
    if parts[0] != "src":
        return node.module or ""
    package = list(parts[1:-1])
    base = package[: len(package) - (node.level - 1)]
    return ".".join(base + ([node.module] if node.module else []))


def _spectrum_conventions(path: str, tree: ast.Module) -> set[str]:
    """Inspect a parsed Python module at a repository-relative source path."""
    if not isinstance(path, str) or not isinstance(tree, ast.Module):
        raise TypeError("expected a path string and an ast.Module")
    if (not path.startswith(("src/", "examples/")) or not path.endswith(".py")
            or ".." in Path(path).parts or "\0" in path):
        raise ValueError("expected a Python file under src/ or examples/")
    conventions = set()
    generators = set()
    modules = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.Import):
            for alias in node.names:
                if alias.name == BAND_MODULE:
                    conventions.add("band")
                elif alias.name in (ORCA_MODULE, ORCA_PACKAGE):
                    name = alias.asname or alias.name
                    modules.add(name)
                    if alias.name == ORCA_PACKAGE:
                        modules.add(f"{name}.wave_spectrum")
        elif isinstance(node, ast.ImportFrom):
            module = _resolve(path, node)
            for alias in node.names:
                name = alias.name
                if module in (BAND_MODULE, "digitalmodel.hydrodynamics"):
                    if name in ("WaveSpectra", "wave_spectra"):
                        conventions.add("band")
                elif f"{module}.{name}" == ORCA_PACKAGE:
                    package = alias.asname or name
                    modules.update({package, f"{package}.wave_spectrum"})
                elif module in (ORCA_MODULE, ORCA_PACKAGE):
                    if name == "wave_spectrum":
                        modules.add(alias.asname or name)
                    else:
                        generators.add(name)

    # A module alias alone does not tell us which generator is used.
    if modules:
        generators.update(
            node.attr for node in ast.walk(tree)
            if isinstance(node, ast.Attribute) and ast.unparse(node.value) in modules
        )
    if generators & wave_spectrum.BAND_NORMALIZED_GENERATORS:
        conventions.add("band")
    if generators & ANALYTIC_GENERATORS:
        conventions.add(wave_spectrum.SPECTRUM_NORMALIZATION)
    if generators & {"generate_spectrum", "*"}:
        conventions.update({"band", wave_spectrum.SPECTRUM_NORMALIZATION})
    return conventions


def _scanned_callers() -> dict[str, set[str]]:
    """Scan UTF-8 Python files under the repository source and example roots."""
    found: dict[str, set[str]] = {}
    for top in ("src", "examples"):
        for file in sorted((ROOT / top).rglob("*.py")):
            path = file.relative_to(ROOT).as_posix()
            if path in NOT_CALLERS:
                continue
            text = file.read_text(encoding="utf-8")
            if not any(token in text for token in ("wave_spectr", "WaveSpectra", "orcawave")):
                continue
            try:
                tree = ast.parse(text)
            except SyntaxError:
                continue
            if conventions := _spectrum_conventions(path, tree):
                found[path] = conventions
    return found


def test_every_spectrum_caller_is_listed():
    scanned = _scanned_callers()
    assert scanned == {path: {conv} for path, conv in {**EXPECTED, **{p: c for p, (c, _) in DEFERRED.items()}}.items()}


@pytest.mark.parametrize("path", sorted(DEFERRED))
def test_deferred_caller_is_still_pinned(path):
    """Each path in DEFERRED must match its own recorded source digest."""
    data = (ROOT / path).read_bytes()
    digest = hashlib.sha256(data).hexdigest()
    record = DEFERRED[path][1]
    if record == "atlases/historical-provenance.json":
        from digitalmodel.parametric import historical_provenance as history

        pin = history.load_index(ROOT)
    else:
        pin = json.loads((ROOT / record).read_text(encoding="utf-8"))
    if record == "atlases/historical-provenance.json":
        assert any(
            entry["workflow_id"] == "fpso-mooring-full"
            and entry["status"] == "VERIFIED"
            and entry["sources"].get(path) == digest
            for entry in pin["atlases"]
        ), f"{path} has no verified FPSO source pin for {digest}"
    else:
        assert pin["sources"][path] == digest
    assert not MARKER.findall(data.decode("utf-8"))


@pytest.mark.parametrize("path", sorted(EXPECTED))
def test_caller_names_its_convention(path):
    stated = MARKER.findall((ROOT / path).read_text(encoding="utf-8"))
    assert stated, f"{path} has no '# Spectrum normalisation (#9110):' line"
    assert set(stated) == {EXPECTED[path]}


@pytest.mark.parametrize("path", sorted(DEFERRED))
def test_pinned_caller_names_its_convention(path):
    caller = ROOT / path
    declaration = caller.with_suffix(".md")
    assert declaration.is_file(), f"{caller.name} has no adjacent spectrum declaration"
    text = declaration.read_text(encoding="utf-8")
    assert MARKER.findall(text) == [DEFERRED[path][0]]
    assert f"[{caller.name}]({caller.name})" in text


def test_marker_words_match_the_libraries():
    assert wave_spectrum.SPECTRUM_NORMALIZATION == "analytic"
    assert wave_spectrum.BAND_NORMALIZED_GENERATORS == {"heuristic_two_peak", "torsethaugen"}
    stated = set(EXPECTED.values()) | {c for c, _ in DEFERRED.values()}
    assert stated <= {"band", wave_spectrum.SPECTRUM_NORMALIZATION}


def test_resolve_relative_import():
    tree = ast.parse("from ..wave_spectra import WaveSpectra")
    path = "src/digitalmodel/hydrodynamics/added_resistance/spectra.py"
    assert _resolve(path, tree.body[0]) == BAND_MODULE
    assert _spectrum_conventions(path, tree) == {"band"}
    helpers = ast.parse("from .wave_spectra import default_frequency_grid")
    assert not _spectrum_conventions("src/digitalmodel/hydrodynamics/models.py", helpers)
    grid_only = ast.parse("from .wave_spectrum import validate_spectral_grid")
    assert not _spectrum_conventions("src/digitalmodel/orcawave/motion_statistics.py", grid_only)


@pytest.mark.parametrize(
    ("source", "expected"),
    [
        ("from .wave_spectrum import heuristic_two_peak as peaks", {"band"}),
        ("from .wave_spectrum import torsethaugen", {"band"}),
        ("from .wave_spectrum import jonswap, heuristic_two_peak", {"analytic", "band"}),
        ("from .wave_spectrum import generate_spectrum", {"analytic", "band"}),
        ("from .wave_spectrum import BAND_NORMALIZED_GENERATORS", set()),
        ("from digitalmodel.orcawave import jonswap", {"analytic"}),
        ("import digitalmodel.orcawave.wave_spectrum as ws\nws.heuristic_two_peak", {"band"}),
        ("from digitalmodel.orcawave import wave_spectrum as ws\nws.jonswap", {"analytic"}),
        ("import digitalmodel.orcawave as ow\now.wave_spectrum.jonswap", {"analytic"}),
        ("from digitalmodel import orcawave as ow\now.wave_spectrum.torsethaugen", {"band"}),
        ("import digitalmodel.orcawave as ow\now.wave_spectrum.generate_spectrum",
         {"analytic", "band"}),
    ],
)
def test_orcawave_generator_imports(tmp_path, monkeypatch, source, expected):
    monkeypatch.setitem(globals(), "ROOT", tmp_path)
    path = "src/digitalmodel/orcawave/caller.py"
    caller = tmp_path / path
    caller.parent.mkdir(parents=True)
    caller.write_text(source, encoding="utf-8")
    assert _scanned_callers() == ({path: expected} if expected else {})


def test_classifier_requires_source_path_and_parsed_module():
    tree = ast.parse("from digitalmodel.orcawave import jonswap")
    for path in (None, "bad path", "src/../caller.py"):
        with pytest.raises((TypeError, ValueError)):
            _spectrum_conventions(path, tree)
    with pytest.raises(TypeError):
        _spectrum_conventions("examples/caller.py", tree.body[0])
