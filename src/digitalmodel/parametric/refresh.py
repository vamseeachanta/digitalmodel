# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Atlas refresh automation (#799, epic #794).

An atlas is a cache of a workflow's response surface. It becomes *stale* when
the basis it was built from changes: the parametric spec, the input template,
the response-relevant source code, or a cited standard edition. This module
fingerprints that basis so staleness is detectable (the query path escalates a
stale atlas) and regenerable (a CI / drift-sentinel job runs ``--check`` and,
on drift, ``--apply``).

The fingerprint deliberately excludes the repo git sha: an atlas is not stale
just because an unrelated commit landed — only when its own basis moves.

Python sources are fingerprinted by their code (scheme ``ast-v2`` in
``fingerprint.py``): a docstring, comment or formatting edit is not a basis
change. Atlases recorded under the earlier raw-byte scheme (``legacy-raw-v1``)
stay readable through ``atlases/fingerprint-equivalence.json``, which pairs each
such record with the ``ast-v2`` fingerprint of the same source bytes.
"""

from __future__ import annotations

from collections.abc import Mapping
import json
import os
import shutil
import subprocess
import sys
from pathlib import Path
from tempfile import mkdtemp
from typing import Any

from digitalmodel.parametric import fingerprint as schemes
from digitalmodel.workflow_registry import load_registry, registry_path

REPO_ROOT = Path(__file__).resolve().parents[3]
REGISTRY = registry_path(REPO_ROOT)
DEFAULT_ATLAS_ROOT = REPO_ROOT / "atlases"
# The scheme new builds record (manifest provenance ``content_fingerprint_scheme``).
# A manifest without that key was recorded under ``legacy-raw-v1``.
FINGERPRINT_SCHEME = schemes.AST
# Historical readers recover this literal to distinguish pre-policy records.
DEFAULT_TOLERANCE: dict[str, Any] = {"metric": "max_rel_error", "threshold": 0.10}
LEGACY_EQUIVALENCE = "atlases/fingerprint-equivalence.json"

# Cited standard editions per basename — the documentary source of the curves
# / formulae an atlas encodes. Bumping an edition invalidates the atlas.
STANDARDS: dict[str, list[dict[str, str]]] = {
    "mooring_fatigue": [{"id": "DNVGL-OS-E301", "edition": "2018-07"}],
    "synthetic_rope_mooring_fatigue": [{"id": "DNV-OS-E301", "edition": "2018-07"}],
    "code_check": [{"id": "API-STD-2RD", "edition": "2013"}],
    "rao_tabulation": [],
    "free_span": [{"id": "DNV-RP-F105", "edition": "2006-02"}],
    "span_rectification": [{"id": "DNV-RP-F105", "edition": "2006-02"}],
    # Public wind-cable scope reference; no MBR factor or clause is established.
    "fowt_mooring": [{"id": "DNV-ST-0359", "edition": "2025-12"}],
    "lifting_lug": [{"id": "AISC-ASD", "edition": "1989"}],
    "pile_capacity": [{"id": "API-RP-2GEO", "edition": "2011"}],
    "anchor_capacity": [{"id": "DNV-RP-E303", "edition": "2005"}],
    "spectral_fatigue": [{"id": "DNV-RP-C203", "edition": "2011-10"},
                         {"id": "DNV-RP-C205", "edition": "2019-09", "amendment": "2021-09"}],
    # The response is the peak static catenary line tension under OCIMF wind and
    # current loads plus a mean wave-drift force; it applies no DNV-OS-E301
    # clause, factor or curve, so no standard edition is cited (#4253).
    "fpso_mooring_full": [],
    "viv_analysis": [{"id": "DNV-RP-F105", "edition": "2017-06"},
                     {"id": "DNV-RP-C205", "edition": "2010-10"}],
    # DNV archive identifier DNV-RP-H103:201402. The exponential persistence
    # model is a screening assumption, not a verified clause requirement.
    "weather_window": [{"id": "DNV-OS-H101", "edition": "2011-10"},
                       {"id": "DNV-RP-H103", "edition": "2014-02"}],
    "mudmat_bearing_capacity": [
        {"id": "DNV-RP-C212", "edition": "2019-09", "amendment": "2021-09"},
    ],
    "inspection_planning": [{"id": "API-510", "edition": "2014"},
                            {"id": "API-570", "edition": "2016"},
                            {"id": "API-653", "edition": "2014"}],
    "riser_fatigue": [{"id": "DNV-RP-C203", "edition": "2011-10"}],
}

# Response-relevant source files per basename: the code whose change would
# alter the computed response (NOT the whole package — excludes generate.py so
# adding an unrelated workflow doesn't invalidate every atlas).
SOURCE_FILES: dict[str, list[str]] = {
    "mooring_fatigue": [
        "src/digitalmodel/mooring_fatigue/curves.py",
        "src/digitalmodel/fatigue/sn_curves.py",
        "src/digitalmodel/fatigue/c203_sn_tables.py",
        "src/digitalmodel/fatigue/damage.py",
        "src/digitalmodel/fatigue/_deterministic.py",
    ],
    # response is a replicated T-N formula; track the workflow so divergence
    # from the source flags the atlas stale.
    "synthetic_rope_mooring_fatigue": [
        "src/digitalmodel/synthetic_rope_mooring_fatigue/workflow.py",
    ],
    "code_check": [
        "src/digitalmodel/orcaflex/code_check_engine.py",
        "src/digitalmodel/common/limits.py",
    ],
    "rao_tabulation": [
        "src/digitalmodel/hydrodynamics/interpolator.py",
        "src/digitalmodel/hydrodynamics/models.py",
    ],
    "free_span": [
        "src/digitalmodel/subsea/pipeline/free_span/__init__.py",
        "src/digitalmodel/subsea/pipeline/free_span/models.py",
        "src/digitalmodel/subsea/pipeline/free_span/span_allowable_length.py",
        "src/digitalmodel/subsea/pipeline/free_span/span_natural_frequency.py",
        "src/digitalmodel/subsea/pipeline/free_span/span_onset_screening.py",
        "src/digitalmodel/subsea/pipeline/free_span/span_viv_response.py",
        "src/digitalmodel/subsea/pipeline/free_span/span_fatigue_damage.py",
        # bilinear S-N curve and its DNV-RP-C203 parameters (#5452)
        "src/digitalmodel/subsea/pipeline/free_span/_bilinear_sn.py",
        "src/digitalmodel/fatigue/c203_sn_tables.py",
        "src/digitalmodel/common/limits.py",
    ],
    # response is the as-surveyed/allowable screen ratio; track the allowable-
    # length engine the workflow calls plus the workflow module itself.
    "span_rectification": [
        "src/digitalmodel/subsea/pipeline/span_rectification.py",
        "src/digitalmodel/subsea/pipeline/free_span/models.py",
        "src/digitalmodel/subsea/pipeline/free_span/span_allowable_length.py",
        "src/digitalmodel/subsea/pipeline/free_span/span_natural_frequency.py",
        "src/digitalmodel/subsea/pipeline/free_span/span_onset_screening.py",
    ],
    "fowt_mooring": [
        "src/digitalmodel/orcaflex/mooring_design_fowt.py",
        "src/digitalmodel/common/limits.py",
    ],
    "lifting_lug": [
        "src/digitalmodel/lifting_lug/workflow.py",
        "src/digitalmodel/lifting_lug/mechanics.py",
        "src/digitalmodel/common/limits.py",
    ],
    "esp_pump_hydraulics": [
        "src/digitalmodel/production_engineering/esp_pump_hydraulics.py",
        "src/digitalmodel/common/limits.py",
    ],
    # response is workability x persistence against a fixed reference hindcast;
    # the persistence/window math lives in the orcaflex weather_window module.
    "weather_window": [
        "src/digitalmodel/orcaflex/weather_window.py",
        "src/digitalmodel/common/limits.py",
    ],
    "mudmat_bearing_capacity": [
        "src/digitalmodel/geotechnical/mudmat.py",
        "src/digitalmodel/common/limits.py",
    ],
    "inspection_planning": [
        "src/digitalmodel/asset_integrity/inspection_planning.py",
    ],
    # the response runs get_sn_curve, so the S-N source and its values count;
    # the wave damage runs through touchdown.assess_touchdown_fatigue (#2165)
    "riser_fatigue": [
        "src/digitalmodel/riser_fatigue/workflow.py",
        "src/digitalmodel/riser_fatigue/touchdown.py",
        "src/digitalmodel/riser_fatigue/validation.py",
        "src/digitalmodel/fatigue/sn_curves.py",
        "src/digitalmodel/fatigue/c203_sn_tables.py",
        "src/digitalmodel/fatigue/damage.py",
        "src/digitalmodel/fatigue/_deterministic.py",
        "src/digitalmodel/common/limits.py",
    ],
    # tip_resistance, alpha, unit friction and unit end bearing are in piles.py
    "pile_capacity": [
        "src/digitalmodel/geotechnical/pile_capacity.py",
        "src/digitalmodel/geotechnical/piles.py",
    ],
    "anchor_capacity": ["src/digitalmodel/geotechnical/anchors.py"],
    "spectral_fatigue": [
        "src/digitalmodel/fatigue/spectral_fatigue.py",
        "src/digitalmodel/hydrodynamics/wave_spectra.py",
    ],
    "fpso_mooring_full": [
        "src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/fpso_full_workflow.py",
        "src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/fpso_full_catenary.py",
        # Chain EA, weight and MBL: #5446 changed EA and the atlas still read as current.
        "src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/component_database.py",
        "src/digitalmodel/marine_ops/marine_analysis/catenary/solver.py",
        # chain MBL/EA coefficients, wave spectrum and OCIMF coefficients (#5452)
        "src/digitalmodel/data_systems/data_procurement/mooring/database_clients/chain_db_client.py",
        "src/digitalmodel/hydrodynamics/wave_spectra.py",
        "src/digitalmodel/marine_ops/marine_engineering/environmental_loading/ocimf.py",
    ],
    "viv_analysis": [
        "src/digitalmodel/subsea/viv_analysis/viv_analysis.py",
        "src/digitalmodel/subsea/viv_analysis/viv_tubular_members.py",
        # pipe section properties: mass, area and stiffness (#5452)
        "src/digitalmodel/infrastructure/base_solvers/marine/pipe_properties.py",
    ],
}

# Modules a response function runs that cannot change an atlas value (#5452).
# tests/parametric/test_atlas_source_trace.py traces every response function
# and fails on a module that is neither in SOURCE_FILES nor here.
EXCUSED_SOURCE_FILES: dict[str, str] = {
    "src/digitalmodel/parametric/generate.py": (
        "holds the response functions themselves; excluded from the fingerprint "
        "by design so an unrelated response edit does not stale every atlas"
    ),
    "src/digitalmodel/common/validate.py": (
        "input guards: return the given number as float or raise; no value is changed"
    ),
    "src/digitalmodel/citations/resolver.py": (
        "locates wiki pages for citation records; no numeric output"
    ),
    "src/digitalmodel/citations/schema.py": (
        "citation record schema and validation; no numeric output"
    ),
    "src/digitalmodel/marine_ops/marine_engineering/mooring_analysis/fpso_full_output.py": (
        "json_safe converts numpy scalars and arrays to Python types; the values "
        "are unchanged. Its file writers and self-check print are not called by "
        "the response"
    ),
    "src/digitalmodel/marine_ops/marine_analysis/catenary/simplified.py": (
        "catenary/solver.py calls only its _finite input guard: return the given "
        "number as float or raise; no value is changed"
    ),
    "src/digitalmodel/marine_ops/marine_analysis/catenary/utils.py": (
        "catenary/solver.py calls only validate_catenary_inputs, which reports "
        "invalid inputs and changes no value"
    ),
}

# Expected state of each licensed-solver library (#801/#831). A library is NOT
# code-computable, so its staleness is judged against what the operator declares
# as current here — not a re-run. Stale = the committed library's recorded
# solver name/version or covered case set no longer matches this expectation
# (e.g. bump `version` once real OrcaWave runs replace the stub, and the stub
# library immediately reads stale -> escalate -> prompts a real run).
LIBRARY_EXPECTATIONS: dict[str, dict[str, Any]] = {
    "diffraction_library": {
        "solver_name": "OrcaWave/AQWA",
        "solver_version": "STUB",
        "cases": ["fpso-design-draft", "fpso-ballast-draft", "semisub-operating"],
    },
    "orcaflex_library": {
        "solver_name": "OrcaFlex/OrcFxAPI",
        "solver_version": "STUB",
        "cases": ["operating-hs2", "storm-hs5", "extreme-hs8"],
    },
    "drilling_riser_envelope": {
        "solver_name": "OrcaFlex/OrcFxAPI",
        "solver_version": "STUB",
        "cases": ["drilling", "connected", "hang_off"],
    },
    "drilling_riser_drift_off": {
        "solver_name": "OrcaFlex/OrcFxAPI",
        "solver_version": "STUB",
        "cases": ["drilling", "connected", "hang_off"],
    },
}


def _registry_rows() -> list[dict[str, Any]]:
    return load_registry(REGISTRY)["workflows"]


def _row(workflow_id: str) -> dict[str, Any]:
    for row in _registry_rows():
        if row["id"] == workflow_id:
            return row
    raise KeyError(f"workflow id not in registry: {workflow_id}")


def parametric_workflow_ids() -> list[str]:
    """Registry ids that declare a parametric: block (i.e. own an atlas)."""
    return [row["id"] for row in _registry_rows() if row.get("parametric")]


def content_fingerprint(
    workflow_id: str, repo_root: Path = REPO_ROOT, scheme: str = FINGERPRINT_SCHEME
) -> str:
    """Hash of everything an atlas's correctness depends on. Stable across
    unrelated commits; changes iff spec / template / source code / standard move.
    Under ``ast-v2`` a docstring, comment or formatting edit is not a change."""
    row = _row(workflow_id)
    block = row["parametric"]
    basename = row["basename"]
    spec = {key: block[key] for key in ("physics", "response", "axes")}
    # Preserve the historical encoding of the generator's default gate.
    # Every other validation policy is part of the build identity.
    tolerance = block.get("tolerance", DEFAULT_TOLERANCE)
    if tolerance != DEFAULT_TOLERANCE:
        spec["tolerance"] = tolerance
    return schemes.fingerprint(
        scheme, spec,
        block.get("response_kwargs", {}),
        STANDARDS.get(basename, []),
        (repo_root / row["input"]).read_bytes(),
        [(rel, (repo_root / rel).read_bytes()) for rel in SOURCE_FILES.get(basename, [])],
    )


def legacy_equivalence(repo_root: Path = REPO_ROOT) -> dict[str, dict[str, str]]:
    """Legacy fingerprint -> ``{"workflow_id", "ast-v2"}`` for the same source bytes."""
    path = repo_root / LEGACY_EQUIVALENCE
    if not path.is_file():
        return {}
    return json.loads(path.read_text(encoding="utf-8"))["records"]


def basis_status(
    workflow_id: str, provenance: Mapping[str, Any], current: str | None = None
) -> tuple[bool, str]:
    """``(stale, reason)`` for an atlas's stored fingerprint against the live basis.

    A ``legacy-raw-v1`` record is current when the equivalence table pairs it
    with today's ``ast-v2`` fingerprint: its code has not changed since the build.
    """
    stored = provenance.get("content_fingerprint")
    if current is None:
        current = content_fingerprint(workflow_id)
    if stored == current:
        return False, "current"
    scheme = provenance.get("content_fingerprint_scheme", schemes.LEGACY)
    if scheme == schemes.LEGACY:
        pair = legacy_equivalence().get(str(stored))
        if pair and pair["workflow_id"] == workflow_id and pair[schemes.AST] == current:
            return False, "current (legacy record; code unchanged since build)"
    return True, "basis changed since build"


def refresh_status(
    workflow_id: str, atlas_root: Path = DEFAULT_ATLAS_ROOT
) -> dict[str, Any]:
    """Compare the live atlas's stored fingerprint with the current basis."""
    from digitalmodel.parametric.atlas import Atlas

    row = _row(workflow_id)
    basename = row["basename"]
    current = content_fingerprint(workflow_id)
    try:
        atlas = Atlas.load(atlas_root, basename)
    except FileNotFoundError:
        return {"workflow_id": workflow_id, "stale": True, "reason": "no atlas built",
                "current": current, "stored": None}
    stored = atlas.provenance.get("content_fingerprint")
    stale, reason = basis_status(workflow_id, atlas.provenance, current)
    return {
        "workflow_id": workflow_id,
        "basename": basename,
        "stale": stale,
        "reason": reason,
        "current": current,
        "stored": stored,
        "atlas_id": atlas.atlas_id,
    }


def library_drift(atlas: Any) -> list[str]:
    """Reasons the given library atlas no longer matches its declared
    expectation (solver name/version, covered case set), or [] if current."""
    expected = LIBRARY_EXPECTATIONS.get(atlas.basename)
    if expected is None:
        return []
    solver = atlas.provenance.get("solver", {})
    cases = (atlas.provenance.get("coverage", {}) or {}).get("covered_cases", [])
    reasons = []
    if solver.get("name") != expected["solver_name"]:
        reasons.append(f"solver name {solver.get('name')!r} != {expected['solver_name']!r}")
    if solver.get("version") != expected["solver_version"]:
        reasons.append(
            f"solver version {solver.get('version')!r} != {expected['solver_version']!r}")
    if set(cases) != set(expected["cases"]):
        reasons.append(f"covered cases {sorted(cases)} != {sorted(expected['cases'])}")
    return reasons


def library_status(
    basename: str, atlas_root: Path = DEFAULT_ATLAS_ROOT
) -> dict[str, Any]:
    """Staleness of a licensed-solver library vs LIBRARY_EXPECTATIONS. Not
    code-recomputable, so a stale library is reported for an operator run, never
    auto-regenerated."""
    from digitalmodel.parametric.atlas import Atlas

    try:
        atlas = Atlas.load(atlas_root, basename)
    except FileNotFoundError:
        return {"basename": basename, "kind": "library", "stale": True,
                "reason": "no library built"}
    reasons = library_drift(atlas)
    stub = atlas.provenance.get("solver", {}).get("licensed") is False
    return {
        "basename": basename,
        "kind": "library",
        "stale": bool(reasons),
        "reason": "; ".join(reasons) if reasons else ("current (STUB)" if stub else "current"),
        "atlas_id": atlas.atlas_id,
    }


def _git_sha(repo_root: Path) -> str:
    try:
        return subprocess.check_output(
            ["git", "-C", str(repo_root), "rev-parse", "--short", "HEAD"], text=True
        ).strip()
    except Exception:  # pragma: no cover
        return "unknown"


def checkout_mismatch(cwd: Path | None, repo_root: Path) -> str | None:
    """Return a warning when the working directory is outside the package checkout.

    ``REPO_ROOT`` follows the imported module, so a shell in one checkout can
    read and write another checkout's atlases (a possible cause of the silent
    no-op in #1350). ``None`` means the working directory is unavailable.
    """
    root = repo_root.resolve()
    if cwd is None:
        return (f"package checkout is {root} but the working directory is unavailable; "
                "refresh reads and writes atlases under the package checkout")
    here = cwd.resolve()
    if here.is_relative_to(root):
        return None
    return (f"package checkout is {root} but working directory is {here}; "
            "refresh reads and writes atlases under the package checkout, "
            "not the working directory")


def _swap_atlas(staged: Path, destination: Path, temporary: Path) -> None:
    """Install the direct-build-equivalent tree, restoring it if rename fails."""
    replacement = temporary / "replacement"
    previous = temporary / "previous"
    if destination.exists():
        shutil.copytree(destination, replacement)
    else:
        replacement.mkdir()
    shutil.copytree(staged, replacement, dirs_exist_ok=True)
    try:
        if destination.exists():
            destination.rename(previous)
        replacement.rename(destination)
    except BaseException:
        if previous.exists() and not destination.exists():
            previous.rename(destination)
        raise


def _rebuild_atlas(workflow_id: str) -> str | None:
    """Install a validated build, or return the reason it was rejected."""
    from digitalmodel.parametric.build import build_atlas_from_registry

    DEFAULT_ATLAS_ROOT.mkdir(parents=True, exist_ok=True)
    temporary = Path(mkdtemp(dir=DEFAULT_ATLAS_ROOT, prefix=".refresh-"))
    destination = None
    try:
        atlas = build_atlas_from_registry(workflow_id, atlas_root=temporary / "build")
        if not isinstance(atlas.validation, Mapping):
            return "validation record is not a mapping; failed validation gate"
        if "passes" not in atlas.validation:
            return "missing key 'passes'; failed validation gate"
        if not atlas.validation["passes"]:
            return "regenerated but failed validation gate"
        destination = DEFAULT_ATLAS_ROOT / atlas.basename
        _swap_atlas(temporary / "build" / atlas.basename, destination, temporary)
    finally:
        if (temporary / "previous").exists() and (
            destination is None or not destination.exists()
        ):
            # Retain the only previous copy if rollback itself cannot rename it.
            print(f"WARNING: refresh recovery directory {os.path.relpath(temporary, REPO_ROOT)}; "
                  "previous atlas retained; restore before retrying")
        else:
            try:
                shutil.rmtree(temporary)
            except OSError:
                print("WARNING: could not remove refresh directory "
                      f"{os.path.relpath(temporary, REPO_ROOT)}; inspect before removal")
    return None


def _record_provenance(workflow_id: str, status: Mapping[str, Any]) -> None:
    """Write the rebuilt atlas's entry into the provenance index (#5385).

    The entry used to be written by hand; #5377 omitted it and main went red.
    """
    from digitalmodel.parametric import historical_provenance as history

    index = REPO_ROOT / history.INDEX
    if not index.is_file() or Path(DEFAULT_ATLAS_ROOT).resolve() != index.parent.resolve():
        return  # a build outside the repository's indexed atlases has no entry
    manifest = DEFAULT_ATLAS_ROOT / status["basename"] / status["atlas_id"] / "manifest.yaml"
    relative = manifest.relative_to(REPO_ROOT).as_posix()
    history.write_record(history.regeneration_record(workflow_id, relative, REPO_ROOT), REPO_ROOT)
    print(f"  recorded {relative} in {history.INDEX}")


def _indexed_root() -> bool:
    """True when refresh writes the repository's own indexed atlases."""
    from digitalmodel.parametric import historical_provenance as history

    index = REPO_ROOT / history.INDEX
    return index.is_file() and Path(DEFAULT_ATLAS_ROOT).resolve() == index.parent.resolve()


def _default_id(basename: str) -> str | None:
    default = DEFAULT_ATLAS_ROOT / basename / "default.txt"
    return default.read_text().strip() if default.is_file() else None


def prune_intermediate(basename: str, atlas_id: str | None, live_id: str | None) -> str | None:
    """Remove an atlas built earlier on this branch and superseded by ``live_id``.

    Only a folder absent from the base commit (the first parent of a pull-request
    merge, else the merge base with ``origin/main``) is removed, with its index
    entry. A folder that exists on the base, or any folder when the base is
    unknown, is kept. Returns the removed folder, relative to the repository.
    """
    from digitalmodel.parametric import historical_provenance as history

    if not (basename and atlas_id and live_id) or atlas_id == live_id or not _indexed_root():
        return None
    folder = DEFAULT_ATLAS_ROOT / basename / atlas_id
    if not folder.is_dir():
        return None
    base = history.base_revision(REPO_ROOT)
    relative = folder.relative_to(REPO_ROOT).as_posix()
    if base is None or history.on_revision(REPO_ROOT, base, relative) is not False:
        return None
    shutil.rmtree(folder)
    history.remove_record(f"{relative}/manifest.yaml", REPO_ROOT)
    return relative


def rerecord_unpublished(workflow_id: str) -> str | None:
    """Rewrite this branch's index entry for a current atlas after a code-neutral edit.

    Under ``ast-v2`` a docstring or comment edit leaves the atlas current, but the
    entry's raw source digests no longer match the tree. Only an entry that the
    base does not hold is rewritten, and only when the rebuilt entry verifies.
    """
    from digitalmodel.parametric import historical_provenance as history

    if not _indexed_root():
        return None
    base = history.base_index(REPO_ROOT)
    basename = _row(workflow_id)["basename"]
    atlas_id = _default_id(basename)
    if base is None or atlas_id is None:
        return None
    index = json.loads((REPO_ROOT / history.INDEX).read_text(encoding="utf-8"))
    relative = f"{DEFAULT_ATLAS_ROOT.relative_to(REPO_ROOT).as_posix()}/{basename}/{atlas_id}/manifest.yaml"
    for row in history.unpublished_entries(index, base):
        if row["manifest"] != relative:
            continue
        try:
            history.verify_checkout(row, REPO_ROOT)
            return None
        except history.EvidenceError:
            history.write_record(history.regeneration_record(workflow_id, relative, REPO_ROOT),
                                 REPO_ROOT)
            return relative
    return None


def record_legacy_equivalence(repo_root: Path = REPO_ROOT) -> list[str]:
    """Pair each live ``legacy-raw-v1`` record whose raw basis is unchanged with
    the ``ast-v2`` fingerprint of the same bytes. Adds pairs; never removes one."""
    from digitalmodel.parametric.atlas import Atlas

    path = repo_root / LEGACY_EQUIVALENCE
    records = legacy_equivalence(repo_root)
    added = []
    for wid in parametric_workflow_ids():
        basename = _row(wid)["basename"]
        try:
            atlas = Atlas.load(repo_root / "atlases", basename)
        except FileNotFoundError:
            continue
        provenance = atlas.provenance
        stored = provenance.get("content_fingerprint")
        if (not stored or stored in records
                or provenance.get("content_fingerprint_scheme", schemes.LEGACY) != schemes.LEGACY
                or stored != content_fingerprint(wid, repo_root, schemes.LEGACY)):
            continue
        records[stored] = {"workflow_id": wid, "manifest": f"atlases/{basename}/{atlas.atlas_id}/manifest.yaml",
                           schemes.AST: content_fingerprint(wid, repo_root, schemes.AST)}
        added.append(wid)
    payload = {
        "schema": "atlas-fingerprint-equivalence-v1",
        "note": ("Each key is a legacy-raw-v1 content_fingerprint stored in an atlas manifest. "
                 "The ast-v2 value is the fingerprint of the same source bytes, recorded while "
                 "the raw basis was unchanged; refresh.basis_status reads the record as "
                 "current while the code is unchanged."),
        "records": dict(sorted(records.items())),
    }
    path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return added


def main(argv: list[str]) -> int:
    """CI drift gate (#833). Exit non-zero when a COMPUTED atlas is stale — a
    code/standard/template change that wasn't regenerated. Libraries (#801) are
    reported but do NOT fail the build (CI can't run a licensed solve) unless
    --strict-libraries is given. --apply regenerates stale computed atlases and
    writes each rebuilt atlas's entry into atlases/historical-provenance.json.
    Exit 2 when a rebuilt computed atlas fails validation; otherwise exit 1
    for enforced staleness or 0 for success. A working directory outside the
    package checkout is reported on standard error and does not change the
    exit status."""
    apply = "--apply" in argv
    if "--record-legacy-equivalence" in argv:
        added = record_legacy_equivalence()
        print(f"recorded {len(added)} legacy fingerprint pair(s) in {LEGACY_EQUIVALENCE}")
        return 0
    strict_libraries = "--strict-libraries" in argv
    validation_failures = []

    try:
        cwd: Path | None = Path.cwd()
    except OSError:
        cwd = None
    mismatch = checkout_mismatch(cwd, REPO_ROOT)
    if mismatch:
        print(f"WARNING: {mismatch}", file=sys.stderr)

    for leftover in sorted(DEFAULT_ATLAS_ROOT.glob(".refresh-*")):
        if leftover.is_dir():
            print(f"WARNING: leftover refresh directory: {leftover.name}")

    stale_ids = []
    current_ids = []
    for wid in parametric_workflow_ids():
        status = refresh_status(wid)
        print(f"[{'STALE' if status['stale'] else 'ok':5}] {wid}  ({status['reason']})")
        (stale_ids if status["stale"] else current_ids).append(wid)

    stale_libs = []
    for basename in LIBRARY_EXPECTATIONS:
        status = library_status(basename)
        print(f"[{'STALE' if status['stale'] else 'ok':5}] {basename} (library)  ({status['reason']})")
        if status["stale"]:
            stale_libs.append(basename)

    if stale_libs:
        print(f"\n{len(stale_libs)} stale library(ies) — need a licensed run "
              f"(operator); not auto-regenerated: {stale_libs}")

    if apply:
        for wid in current_ids:
            rewritten = rerecord_unpublished(wid)
            if rewritten:
                print(f"  re-recorded {rewritten}: code unchanged, source bytes changed")

    if apply and stale_ids:
        remaining_stale = []
        try:
            for wid in stale_ids:
                print(f"refreshing {wid} ...")
                try:
                    previous_id = _default_id(_row(wid)["basename"])
                except KeyError:
                    previous_id = None
                reason = _rebuild_atlas(wid)
                if reason is not None:
                    validation_failures.append((wid, reason))
                else:
                    status = refresh_status(wid)
                    if not status["stale"]:
                        _record_provenance(wid, status)
                        # Only the final build of a branch is kept; main is never pruned.
                        pruned = prune_intermediate(status.get("basename", ""), previous_id,
                                                    status.get("atlas_id"))
                        if pruned:
                            print(f"  removed {pruned}: built on this branch, now superseded")
                    if status["stale"]:
                        remaining_stale.append(wid)
                        location = Path(os.path.relpath(DEFAULT_ATLAS_ROOT, REPO_ROOT))
                        if "basename" in status:
                            location /= status["basename"]
                        if "atlas_id" in status:
                            location /= status["atlas_id"]
                        print(f"  ERROR: {wid} still stale after rebuild at {location.as_posix()} "
                              f"({status['reason']}); stored={status['stored']} "
                              f"current={status['current']}")
        finally:
            for wid, reason in validation_failures:
                print(f"  WARNING: {wid} {reason}")
        stale_ids = remaining_stale

    if not stale_ids and not stale_libs and not validation_failures:
        print("all atlases current")
    fail = bool(stale_ids) or (strict_libraries and bool(stale_libs))
    if stale_ids and not apply:
        print(f"\n{len(stale_ids)} stale computed atlas(es); run with --apply to regenerate")
    if validation_failures:
        print(f"{len(validation_failures)} rebuilt computed atlas(es) failed validation; "
              "previous version of each kept; exit status 2")
        return 2
    return 1 if fail else 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
