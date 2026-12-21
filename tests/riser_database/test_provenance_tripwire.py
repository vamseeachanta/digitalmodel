"""#1259 provenance-token tripwire (plan v2 D4) — in-context hard gate.

Auto-extracts provenance name tokens and project numbers from the PRIVATE
registry's linked source pages (slugs + `sources:` frontmatter) and asserts
none appear, case/separator-normalized, in ANY public riser-DB artifact.

This is the scoped, regex-capable complement to the workspace-hub deny list:
famous public-domain field/rig names cannot live in the GLOBAL deny list
(they legitimately appear in worldenergydata's regulatory datasets), so THIS
test is where they are enforced for digitalmodel. Loud skip standalone.
"""

from __future__ import annotations

import re
from pathlib import Path

import pytest

from digitalmodel.drilling_riser.calc_contracts import resolve_wiki_root

from digitalmodel.riser_database.loader import DEFAULT_DB_ROOT

REPO_ROOT = Path(__file__).resolve().parents[2]
REGISTRY_REL = "wikis/riser-projects/wiki/datasets/stackup-registry.md"

#: Generic engineering/document words that appear in slugs but are not
#: provenance names. Anything NOT here and >=4 chars is treated as a name.
#: Extended for the #1279 wave-2 registry (dm#1259 follow-on): the new source
#: pages' slugs/paths carry many generic engineering + filesystem words whose
#: normalized substrings occur in long-merged public artifacts (e.g. "tension"
#: in "tensioner", "water"/"depth" in "water_depth_band", "drill" in
#: "drillship", "king" in "-king" gerunds, "visio" in "revision"). Real
#: provenance names (fields, rigs, clients, programs) stay OUT of this list.
_STOPWORDS = {
    "analysis",
    "assessment",
    "basis",
    "compliant",
    "concept",
    "conductors",
    "data",
    "design",
    "deep",
    "development",
    "drilling",
    "engineering",
    "fatigue",
    "foundation",
    "joint",
    "library",
    "mode",
    "multi",
    "normalization",
    "overview",
    "presentation",
    "proj",
    "projects",
    "registry",
    "results",
    "riser",
    "risers",
    "sidetrack",
    "source",
    "sources",
    "stackup",
    "study",
    "summary",
    "ttr",
    "well",
    "wellhead",
    "wellheads",
    "wells",
    "wiki",
    "wikis",
    "workbook",
    "client",
    "share",
    "operational",
    "market",
    # -- #1279 wave-2 generic additions ------------------------------------
    "adapter",
    "additional",
    "archive",
    "assembly",
    "auto",
    "buoyancy",
    "code",
    "comments",
    "completion",
    "conductor",
    "content",
    "database",
    "depth",
    "docs",
    "draft",
    "drawing",
    "drawings",
    "drill",
    "drive",
    "family",
    "files",
    "flex",
    "from",
    "generic",
    "hard",
    "king",
    "landing",
    "limits",
    "list",
    "lmrp",
    "load",
    "long",
    "main",
    "model",
    "monitoring",
    "names",
    "normal",
    "orcaflex",
    "package",
    "prod",
    "production",
    "project",
    "python",
    "query",
    "reference",
    "report",
    "reports",
    "riserless",
    "riserstackup",
    "safety",
    "sbop",
    "stack",
    "stackups",
    "stres",
    "string",
    "subsea",
    "system",
    "technical",
    "tension",
    "test",
    "tree",
    "visio",
    "water",
    "weight",
    "weights",
    "workover",
    # -- #1453 wave-2 calc-contract generic additions: new post-knowledge base issue 826
    # source-page slugs carry these generic document/engineering words whose
    # normalized substrings occur in long-merged public artifacts (e.g.
    # "installation" in twin_loop.py/decision_spine.py prose, "sheets" in
    # "sheet-side", "workbooks" in golden-test docstrings). Real provenance
    # names (fields, rigs, clients, programs) stay OUT of this list.
    "installation",
    "sheets",
    "workbooks",
    "detailed",
    "general",
    "running",
    # -- folder labels and generic words in the registry's source paths; each one
    # also occurs in public prose or code ("the phase angle", "csr_matrix", "two
    # others", "all five folders", "deep_water" after normalization). The names
    # beside them on the same path stay enforced:
    # test_ordinary_words_are_not_names_but_the_name_beside_them_is.
    "deepwater",
    "folder",
    "folders",
    "matrix",
    "others",
    "phase",
}

#: Round band-edge numerals used by the public ``water_depth_band`` scheme.
#: They appear in folder/file names on the private side (e.g. a phase folder
#: or a depth-suffixed workbook), but as PUBLIC tokens they are the sanctioned
#: coarse-band boundaries — never identifying. Project numbers stay enforced.
_BAND_EDGE_NUMBERS = {"500", "1000", "1500", "2000", "3000", "4000", "5000"}

_PUBLIC_ARTIFACTS = (
    DEFAULT_DB_ROOT / "config_catalog.csv",
    DEFAULT_DB_ROOT / "standards_crosswalk.csv",
    DEFAULT_DB_ROOT / "material_sn_scf_dff.csv",
    DEFAULT_DB_ROOT / "riser_stackup.csv",
    DEFAULT_DB_ROOT / "rig_riser_interface.csv",
    DEFAULT_DB_ROOT / "manifest.yaml",
    REPO_ROOT / "scripts" / "riser_database" / "sources.yml",
    REPO_ROOT / "scripts" / "riser_database" / "build_tables.py",
    REPO_ROOT / "docs" / "riser_database.md",
    REPO_ROOT / "src" / "digitalmodel" / "riser_database" / "loader.py",
    REPO_ROOT / "src" / "digitalmodel" / "riser_database" / "getters.py",
    # #1280 assembly engine artifacts (discuss the 16Q formula; must carry
    # no provenance tokens):
    REPO_ROOT / "src" / "digitalmodel" / "drilling_riser" / "assembly.py",
    REPO_ROOT / "tests" / "drilling_riser" / "test_assembly.py",
    REPO_ROOT / "tests" / "drilling_riser" / "test_assembly_golden.py",
    # #1281 / #1345 operating-envelope + conductor analytical code: reproduces
    # wellhead/conductor engagements, so it must carry no provenance tokens.
    REPO_ROOT / "src" / "digitalmodel" / "drilling_riser" / "envelope.py",
    REPO_ROOT / "src" / "digitalmodel" / "drilling_riser" / "envelope_modes.yml",
    REPO_ROOT / "src" / "digitalmodel" / "drilling_riser" / "riser_response.py",
    REPO_ROOT / "src" / "digitalmodel" / "drilling_riser" / "conductor_response.py",
    REPO_ROOT / "tests" / "drilling_riser" / "test_envelope.py",
    REPO_ROOT / "tests" / "drilling_riser" / "test_conductor_response.py",
    # twin A #1373 telemetry ingestion: pure reducer over a synthetic fixture. It
    # carries no provenance tokens by construction; gated (module + test + fixture)
    # so any future edit that introduces one is caught. NOTE: the tripwire's tokens
    # come from the private riser-projects registry, so it does NOT cover vessel /
    # DP-vendor identifiers — that scrub is enforced by the fixture identity-key
    # assertion in test_telemetry_inputs.py plus human review, not by this gate.
    REPO_ROOT / "src" / "digitalmodel" / "drilling_riser" / "telemetry_inputs.py",
    REPO_ROOT / "tests" / "drilling_riser" / "test_telemetry_inputs.py",
    REPO_ROOT
    / "tests"
    / "drilling_riser"
    / "fixtures"
    / "telemetry_snapshot_sample.json",
    # twin B #1374 residual-correction seam: the domain-neutral residual spine, the
    # riser adapter, its tests + synthetic fixture. Pure math / synthetic pairs,
    # carrying no provenance tokens by construction; gated so any future edit is
    # caught (same vessel/identity caveat as twin A — enforced by the fixture
    # identity-key assertion in test_response_correction.py + human review).
    REPO_ROOT / "src" / "digitalmodel" / "residual" / "model.py",
    REPO_ROOT / "src" / "digitalmodel" / "residual" / "skill.py",
    REPO_ROOT / "src" / "digitalmodel" / "drilling_riser" / "response_correction.py",
    REPO_ROOT / "tests" / "drilling_riser" / "test_response_correction.py",
    REPO_ROOT
    / "tests"
    / "drilling_riser"
    / "fixtures"
    / "response_residual_pairs.json",
    # twin C #1375 drift-off screen: the analytical module, its banded generic
    # config (vessel particulars — a fingerprinting surface), the stub build
    # script, tests + synthetic fixture. Gated so any future edit is caught (same
    # vessel/identity caveat — enforced by the config-banding + fixture identity-key
    # assertions in test_drift_off.py + human review).
    REPO_ROOT / "src" / "digitalmodel" / "drilling_riser" / "drift_off.py",
    REPO_ROOT / "src" / "digitalmodel" / "drilling_riser" / "drift_off_config.yml",
    REPO_ROOT / "scripts" / "parametric" / "build_drilling_riser_drift_off_library.py",
    REPO_ROOT / "tests" / "drilling_riser" / "test_drift_off.py",
    REPO_ROOT / "tests" / "drilling_riser" / "fixtures" / "drift_off_sample.json",
    # #1377 twin E: the shared per-point composition engine + the rolling GO/CAUTION/
    # NO-GO integration, the shared decision spine, and the synthetic metocean fixture.
    REPO_ROOT / "src" / "digitalmodel" / "drilling_riser" / "twin_loop.py",
    REPO_ROOT / "src" / "digitalmodel" / "decision_spine.py",
    REPO_ROOT / "tests" / "drilling_riser" / "test_twin_loop.py",
    REPO_ROOT / "tests" / "drilling_riser" / "fixtures" / "monitor_metocean_track.json",
)


def _normalize(text: str) -> str:
    return re.sub(r"[\s_\-]+", "", text).casefold()


def _wiki_base() -> Path:
    root = resolve_wiki_root()
    if root is not None:
        return root
    pytest.skip(
        "knowledge base not available (standalone mode) — the provenance-token "
        "tripwire is part of the in-context merge gate"
    )


def _provenance_tokens() -> tuple[set[str], set[str]]:
    """(name_tokens, number_tokens) from registry-linked source pages."""
    base = _wiki_base()
    registry = (base / REGISTRY_REL).read_text()
    linked = set(re.findall(r"\.\./sources/([a-z0-9\-]+)\.md", registry))
    names: set[str] = set()
    numbers: set[str] = set()

    def harvest(text: str) -> None:
        for word in re.findall(r"[A-Za-z]{4,}", text):
            if word.casefold() not in _STOPWORDS:
                names.add(word.casefold())
        for num in re.findall(r"\b[1-9]\d{3,4}\b", text):
            if num not in _BAND_EDGE_NUMBERS:
                numbers.add(num)

    for slug in linked:
        harvest(slug.replace("-", " "))
        page = base / "wikis/riser-projects/wiki/sources" / f"{slug}.md"
        if not page.is_file():
            continue
        frontmatter = page.read_text().split("---", 2)[1]
        for line in frontmatter.splitlines():
            if "ace-share:" in line:
                harvest(line)
    assert names or numbers, "token extraction came back empty — parser drift?"
    return names, numbers


def test_no_provenance_tokens_in_public_artifacts():
    names, numbers = _provenance_tokens()
    violations = []
    for path in _PUBLIC_ARTIFACTS:
        if not path.is_file():
            continue
        raw = path.read_text()
        normalized = _normalize(raw)
        for token in names:
            if _normalize(token) in normalized:
                violations.append(
                    (path.name, f"name-token #{sorted(names).index(token)}")
                )
        for num in numbers:
            if re.search(rf"\b{num}\b", raw):
                violations.append((path.name, f"project-number {num}"))
    assert not violations, (
        "provenance tokens leaked into public artifacts (tokens not echoed): "
        f"{violations}"
    )


def test_ordinary_words_are_not_names_but_the_name_beside_them_is(
    tmp_path, monkeypatch
):
    """Generic path words are dropped; an invented name on the same path is kept.

    The registry here is synthetic, so this also runs without the knowledge base."""
    slug = "zzinventedfield-deepwater-phase-2-riser-study"
    registry = tmp_path / REGISTRY_REL
    registry.parent.mkdir(parents=True)
    registry.write_text(f"[source](../sources/{slug}.md)\n")
    page = registry.parents[1] / "sources" / f"{slug}.md"
    page.parent.mkdir(parents=True)
    page.write_text(
        "---\nsources:\n  - ace-share:Folders/Matrix Buoyancy Folder/OTHERS/"
        "Zzinventedrig Phase 2/98761-CAL.xls\n---\nbody\n"
    )
    monkeypatch.setattr(f"{__name__}._wiki_base", lambda: tmp_path)
    names, numbers = _provenance_tokens()
    assert names == {"zzinventedfield", "zzinventedrig"}
    assert numbers == {"98761"}
    # The kept name is still found when separators split it.
    assert "zzinventedfield" in _normalize("the Zz-Invented_Field job in deep_water")


def test_new_analytical_code_is_gated():
    """#1345 [G-1]: the envelope + conductor analytical code must be inside the
    scanned artifact set (it reproduces wellhead/conductor engagements)."""
    scanned = {p.name for p in _PUBLIC_ARTIFACTS}
    for required in (
        "envelope.py",
        "conductor_response.py",
        "riser_response.py",
        "envelope_modes.yml",
        "telemetry_inputs.py",
        "response_correction.py",
        "model.py",
        "skill.py",
        "drift_off.py",
        "twin_loop.py",
        "decision_spine.py",
    ):
        assert (
            required in scanned
        ), f"{required} is not gated by the provenance tripwire"


def test_scan_would_catch_a_planted_token(tmp_path):
    """Prove the scan mechanism catches a provenance token in a .py-style file
    (the gate is only useful if it actually fires on the new file type)."""
    names, _ = _provenance_tokens()
    if not names:
        pytest.skip("no name tokens in the private registry to plant")
    planted = sorted(names)[0]
    f = tmp_path / "conductor_like.py"
    f.write_text(f"# soil calibration note from the {planted} job\nK = 5.0e6\n")
    normalized = _normalize(f.read_text())
    assert _normalize(planted) in normalized  # caught


def _operability_atlas_text_files():
    """Resolve the operability atlas's text files DYNAMICALLY via default.txt.

    The atlas id is a content hash that changes on every rebuild, so a hardcoded
    path in _PUBLIC_ARTIFACTS would silently 404 (and skip) after a refresh. Glob
    the basename dir instead so the scan can never orphan (#1283)."""
    base = REPO_ROOT / "atlases" / "drilling_riser_operability"
    default = base / "default.txt"
    assert default.is_file(), "operability atlas default.txt is missing"
    atlas_dir = base / default.read_text().strip()
    return [atlas_dir / "manifest.yaml", atlas_dir / "surrogate.json"]


def test_no_provenance_tokens_in_operability_atlas():
    """The committed operability atlas's config tokens (echoed as text in
    manifest.yaml + surrogate.json) must carry no private-registry name/number
    token. In-context gate (skips standalone, like the rest of this file)."""
    names, numbers = _provenance_tokens()
    paths = _operability_atlas_text_files()
    missing = [str(path.relative_to(REPO_ROOT)) for path in paths if not path.is_file()]
    assert not missing, f"operability atlas default points at missing files: {missing}"
    violations = []
    for path in paths:
        raw = path.read_text()
        normalized = _normalize(raw)
        for token in names:
            if _normalize(token) in normalized:
                violations.append(
                    (path.name, f"name-token #{sorted(names).index(token)}")
                )
        for num in numbers:
            if re.search(rf"\b{num}\b", raw):
                violations.append((path.name, f"project-number {num}"))
    assert (
        not violations
    ), f"provenance tokens leaked into the operability atlas: {violations}"


def _drift_off_atlas_text_files():
    """Resolve the drift-off STUB library's text files DYNAMICALLY via default.txt
    (the atlas id is a content hash; never hardcode it) — #1375, mirrors the
    operability-atlas scan."""
    base = REPO_ROOT / "atlases" / "drilling_riser_drift_off"
    default = base / "default.txt"
    if not default.is_file():
        return []
    atlas_dir = base / default.read_text().strip()
    return [atlas_dir / "manifest.yaml", atlas_dir / "surrogate.json"]


def test_no_provenance_tokens_in_drift_off_atlas():
    """The committed drift-off stub library's text files must carry no
    private-registry name/number token. In-context gate (skips standalone)."""
    names, numbers = _provenance_tokens()
    violations = []
    for path in _drift_off_atlas_text_files():
        if not path.is_file():
            continue
        raw = path.read_text()
        normalized = _normalize(raw)
        for token in names:
            if _normalize(token) in normalized:
                violations.append(
                    (path.name, f"name-token #{sorted(names).index(token)}")
                )
        for num in numbers:
            if re.search(rf"\b{num}\b", raw):
                violations.append((path.name, f"project-number {num}"))
    assert (
        not violations
    ), f"provenance tokens leaked into the drift-off atlas: {violations}"
