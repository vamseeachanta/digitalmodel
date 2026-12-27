"""Each spectrum caller names the band convention it uses (#9110).

``hydrodynamics.wave_spectra`` scales the sampled band to m0 = Hs^2/16
("band"); ``orcawave.wave_spectrum`` keeps the analytic amplitude
("analytic", its ``SPECTRUM_NORMALIZATION``). A caller states which one it
uses with a comment line ``# Spectrum normalisation (#9110): <convention>``.
A comment does not move the atlas code fingerprint (``ast-v2``). A caller
whose raw bytes a published atlas record pins is listed in DEFERRED instead.

The scan below finds every module in src/ and examples/ that imports a
spectrum from either library, so a new caller without the line fails here.
"""

import ast
import hashlib
import re
from pathlib import Path

import pytest

from digitalmodel.orcawave import wave_spectrum as analytic_lib

ROOT = Path(__file__).resolve().parents[2]
MARKER = re.compile(r"^\s*# Spectrum normalisation \(#9110\): (\w+)\b", re.M)

BAND_MODULE = "digitalmodel.hydrodynamics.wave_spectra"
ANALYTIC_MODULE = "digitalmodel.orcawave.wave_spectrum"
# Names of the analytic library that are not a spectrum (grid checks only).
ANALYTIC_NON_SPECTRUM = {"validate_spectral_grid", "SPECTRUM_NORMALIZATION"}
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


def _spectrum_library(path: str, node: ast.ImportFrom) -> str | None:
    module = _resolve(path, node)
    names = {alias.name for alias in node.names}
    # WaveSpectra is the band library's only spectrum generator; its grid
    # helpers and constants (default_frequency_grid, RESPONSE_*) are not.
    if (module in (BAND_MODULE, "digitalmodel.hydrodynamics") and "WaveSpectra" in names) or (
        module == "digitalmodel.hydrodynamics" and "wave_spectra" in names
    ):
        return "band"
    if module == ANALYTIC_MODULE and names - ANALYTIC_NON_SPECTRUM:
        return "analytic"
    return None


def _scanned_callers() -> dict[str, set[str]]:
    found: dict[str, set[str]] = {}
    for top in ("src", "examples"):
        for file in sorted((ROOT / top).rglob("*.py")):
            path = file.relative_to(ROOT).as_posix()
            if path in NOT_CALLERS:
                continue
            text = file.read_text(encoding="utf-8")
            if "wave_spectr" not in text and "WaveSpectra" not in text:
                continue
            try:
                tree = ast.parse(text)
            except SyntaxError:
                continue
            for node in ast.walk(tree):
                if isinstance(node, ast.Import):
                    modules = {alias.name for alias in node.names}
                    library = ("band" if BAND_MODULE in modules else
                               "analytic" if ANALYTIC_MODULE in modules else None)
                    if library:
                        found.setdefault(path, set()).add(library)
                elif isinstance(node, ast.ImportFrom):
                    library = _spectrum_library(path, node)
                    if library:
                        found.setdefault(path, set()).add(library)
    return found


def test_every_spectrum_caller_is_listed():
    scanned = _scanned_callers()
    assert scanned == {path: {conv} for path, conv in {**EXPECTED, **{p: c for p, (c, _) in DEFERRED.items()}}.items()}


@pytest.mark.parametrize("path", sorted(DEFERRED))
def test_deferred_caller_is_still_pinned(path):
    """Fails once the pin moves, so the line is then added to the caller."""
    data = (ROOT / path).read_bytes()
    pin = (ROOT / DEFERRED[path][1]).read_text(encoding="utf-8")
    assert hashlib.sha256(data).hexdigest() in pin
    assert not MARKER.findall(data.decode("utf-8"))


@pytest.mark.parametrize("path", sorted(EXPECTED))
def test_caller_names_its_convention(path):
    stated = MARKER.findall((ROOT / path).read_text(encoding="utf-8"))
    assert stated, f"{path} has no '# Spectrum normalisation (#9110):' line"
    assert set(stated) == {EXPECTED[path]}


def test_marker_words_match_the_libraries():
    assert analytic_lib.SPECTRUM_NORMALIZATION == "analytic"
    stated = set(EXPECTED.values()) | {c for c, _ in DEFERRED.values()}
    assert stated <= {"band", analytic_lib.SPECTRUM_NORMALIZATION}


def test_resolve_relative_import():
    node = ast.parse("from ..wave_spectra import WaveSpectra").body[0]
    path = "src/digitalmodel/hydrodynamics/added_resistance/spectra.py"
    assert _resolve(path, node) == BAND_MODULE
    assert _spectrum_library(path, node) == "band"
    helpers = ast.parse("from .wave_spectra import default_frequency_grid").body[0]
    assert _spectrum_library("src/digitalmodel/hydrodynamics/models.py", helpers) is None
    grid_only = ast.parse("from .wave_spectrum import validate_spectral_grid").body[0]
    assert _spectrum_library("src/digitalmodel/orcawave/motion_statistics.py", grid_only) is None
