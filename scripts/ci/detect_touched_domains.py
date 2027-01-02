#!/usr/bin/env python3
# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Detect digitalmodel test domains touched by a change set."""

from __future__ import annotations

import argparse
import copy
import json
import posixpath
import re
import subprocess
import sys
import tomllib
from dataclasses import dataclass
from pathlib import Path

ROOT_RE = re.compile(r"`(tests/[^`]+)`")
SHA256_RE = re.compile(r"[0-9a-fA-F]{64}")
MAX_MANIFEST_BYTES = 5 * 1024 * 1024
PYPROJECT_PATH = "pyproject.toml"
FULL_MATRIX_PREFIXES = ("src/digitalmodel/",)
# Measured routes for source packages: which shards read each folder while they
# run. Written by scripts/ci/derive_src_routes.py from a read trace; a source
# path with no row here keeps the full matrix.
SRC_ROUTES_PATH = "scripts/ci/src_domain_routes.json"
SRC_ROUTES_FILE = Path(__file__).resolve().with_name("src_domain_routes.json")
SrcRoutes = dict[str, "tuple[str, ...] | None"]
FULL_MATRIX_PATHS = {
    # A change to the table changes which shards later changes run.
    SRC_ROUTES_PATH,
    ".claude/quality-gates.yaml",
    "tests/DOMAINS.md",
    "tests/conftest.py",
    # The repository-root conftest.py carries collect_ignore, which decides what
    # a recursive collect can see at all. It belongs here for the same reason
    # pytest.ini does: an edit to either can add or remove tests everywhere, so
    # it must dispatch every shard. Omitting it would make the root exclusions
    # LESS CI-sensitive after #1977 moved them out of pytest.ini -- someone
    # adding "tests" to collect_ignore would otherwise dispatch nothing at all.
    "conftest.py",
    "pytest.ini",
    PYPROJECT_PATH,
    # Every shard installs from the lockfile, including on scoped develop pushes.
    "uv.lock",
    # The engine dispatches every analysis. The shard closure requires the full
    # matrix for it, whatever a read trace reports (tests/scripts/test_closure_selection.py).
    "src/digitalmodel/engine.py",
}
DOMAIN_PATHS: tuple[tuple[str, tuple[str, ...]], ...] = (
    ("src/digitalmodel/process_piping/", ("asset-integrity",)),
    ("src/digitalmodel/water_pipelines/", ("asset-integrity",)),
    (
        "src/digitalmodel/infrastructure/utils/pipe_friction.py",
        ("asset-integrity", "field-development"),
    ),
    # The workflows gate collects tests/scripts/ and tests/workflows/, including
    # readers of these CI files outside the dedicated harness.
    (".github/workflows/quality-gates-by-domain.yml", ("workflows",)),
    ("scripts/ci/detect_touched_domains.py", ("workflows",)),
    ("scripts/ci/replay_shard_selection.py", ("workflows",)),
    ("scripts/enforcement/", ("workflows",)),
    ("data/bha_database/", ("subsea",)),
    ("data/bha_standards/", ("subsea",)),
    ("scripts/bha_database/", ("subsea",)),
    ("data/riser_capability/", ("subsea",)),
    ("data/riser_fleet_study/", ("subsea",)),
    ("scripts/riser_capability/", ("subsea",)),
    # Inputs read by the inventory generator and its checks: the database files
    # named in riser_types.yml (directories where they are dedicated, exact files
    # where the folder is shared) and the excluded models' PROVENANCE.md files.
    ("data/riser_database/", ("subsea",)),
    # Catalogue contracts are validated by loaders in infrastructure-core;
    # subsea checks their inventory and register entries.
    ("data/riser_database/structure_properties/", ("infrastructure-core", "subsea")),
    ("data/riser_buoyancy/", ("infrastructure-core", "subsea")),
    ("data/riser_coatings/", ("infrastructure-core", "subsea")),
    ("data/flexible_riser_configurations/", ("subsea",)),
    ("data/hybrid_riser_towers/", ("subsea",)),
    ("data/slor_bsr_configurations/", ("subsea",)),
    ("data/steel_lazy_wave_risers/", ("subsea",)),
    ("data/slwr_design_bases/", ("infrastructure-core", "subsea")),
    ("data/ttr_design_bases/", ("infrastructure-core", "subsea")),
    ("data/drilling_riser_stackups/", ("subsea",)),
    ("data/landing_strings/", ("subsea",)),
    ("data/landing_string_joints/", ("subsea",)),
    ("data/riser_joints/", ("infrastructure-core", "subsea")),
    ("data/riser_tensioners/", ("infrastructure-core", "subsea")),
    ("data/scr_configurations/", ("infrastructure-core", "subsea")),
    ("data/scr_design_bases/", ("infrastructure-core", "subsea")),
    ("data/scr_field_installations/", ("infrastructure-core", "subsea")),
    ("data/scr_touchdown_soil/", ("infrastructure-core", "subsea")),
    ("data/pipelay_installation/", ("infrastructure-core", "subsea")),
    ("data/line_pipe/", ("infrastructure-core", "subsea")),
    ("data/umbilicals/", ("subsea",)),
    ("data/dynamic_cables/", ("subsea",)),
    ("data/flexible_pipe/", ("infrastructure-core", "subsea")),
    ("data/soil_stiffness/", ("infrastructure-core", "subsea")),
    ("data/geotechnical/", ("subsea",)),
    ("data/pile_axial_capacity/", ("infrastructure-core", "subsea")),
    ("data/mooring_chain/", ("infrastructure-core", "subsea")),
    ("data/fatigue/", ("subsea",)),
    ("data/floating_wind_platforms/", ("subsea",)),
    ("data/fixed_wind_supports/", ("subsea",)),
    ("data/jacket_frames/", ("subsea",)),
    ("data/rao_database.parquet", ("subsea",)),
    ("data/spudcan_penetration/", ("subsea",)),
    # Read by geotechnical/spudcan_clay_crust_cases.py (specialized), #7713.
    ("data/spudcan_clay_crust/", ("specialized",)),
    # Read by subsea/pipeline/free_span/span_cases.py and counted by the register (both subsea), #7298.
    ("data/free_span/", ("subsea",)),
    ("data/f110_friction_bounds/", ("subsea",)),
    # Read by data_systems/engineering_databases.py (infrastructure-core) and subsea/pipeline/global_buckling (subsea), and counted by the register (subsea), #7299.
    ("data/lateral_buckling/", ("infrastructure-core", "subsea")),
    # Read by data_systems/environmental_load_cases.py (infrastructure-core) and counted by the register (subsea), #7288.
    ("data/environmental_load_cases/", ("infrastructure-core", "subsea")),
    # Read by geotechnical/lateral_pile_cases.py (specialized) and counted by the register (subsea), #7317.
    ("data/lateral_pile/", ("specialized", "subsea")),
    # Read by geotechnical/anchor_cases.py (specialized) and counted by the register (subsea), #7320.
    ("data/anchors/", ("specialized", "subsea")),
    # Read by parametrics/case_spec_examples.py (tests in orcaflex-solver) and counted by the register (subsea), #7287.
    ("data/case_spec_examples/", ("orcaflex-solver", "subsea")),
    # Read by data_systems/regional_metocean.py (infrastructure-core) and subsea/pipeline/free_span (subsea), and counted by the register (subsea), #7309.
    ("data/regional_metocean/", ("infrastructure-core", "subsea")),
    # Read by data_systems/wave_scatter.py and regional_metocean.py (infrastructure-core) and subsea/pipeline/free_span (subsea), and counted by the register (subsea), #7313.
    ("data/wave_scatter/", ("infrastructure-core", "subsea")),
    # Read by marine_ops/installation/lift_structure_cases.py (marine-ops-other) and counted by the register (subsea), #7305.
    ("data/subsea_lift_structures/", ("marine-ops-other", "subsea")),
    # Read by marine_ops/floating_hosts.py and counted by the register (subsea), #7304.
    ("data/floating_hosts/", ("subsea",)),
    # Read by geotechnical/pipe_soil_inputs.py (specialized) and counted by the register (subsea), #7322.
    ("data/pipe_soil/", ("specialized", "subsea")),
    # Read by geotechnical/regional_soil_profiles.py (specialized) and counted by the register (subsea), #7315.
    ("data/regional_soil_profiles/", ("specialized", "subsea")),
    # Read by subsea/on_bottom_stability/stability_cases.py and counted by the register (both subsea), #7297.
    ("data/on_bottom_stability/", ("subsea",)),
    # Read by subsea/on_bottom_stability/stability_cases.py (seabed roughness, Table 3-1), #7297.
    ("data/seabed_roughness/", ("subsea",)),
    ("data/f109_peak_load_coefficients/", ("subsea",)),
    ("data/f109_soil_friction/", ("subsea",)),
    ("data/pipeline_weight_coats/", ("subsea",)),
    # Read by data_systems/seawater_properties.py (infrastructure-core) and counted by the register (subsea), #7314.
    ("data/seawater_properties/", ("infrastructure-core", "subsea")),
    ("data/marine_growth/", ("infrastructure-core", "subsea")),
    ("data/mudmat_soil/", ("subsea",)),
    # Read by geotechnical/f105_soil_stiffness.py (specialized) and counted by the register (subsea), #7315.
    ("data/pipe_soil_dynamic_stiffness/", ("specialized", "subsea")),
    ("data/rigid_jumpers/", ("subsea",)),
    ("data/flexible_jumpers/", ("subsea",)),
    ("data/rao_database.manifest.json", ("subsea",)),
    ("data/drilling_rigs/", ("subsea",)),
    ("data/vessels/", ("subsea",)),
    ("config/pipe/", ("subsea",)),
    ("docs/domains/orcaflex/risers/", ("contracts", "subsea")),
    ("docs/domains/orcaflex/library/line_types/", ("contracts", "subsea")),
    ("docs/domains/orcaflex/library/buoy_types/", ("contracts", "subsea")),
    ("docs/domains/risers/riser-capability-inventory.md", ("contracts", "subsea")),
    ("docs/domains/risers/riser-input-database-register.md", ("contracts", "subsea")),
    ("docs/domains/risers/riser-input-database-register.json", ("contracts", "subsea")),
    ("scripts/risers/analytical_riser_regression.py", ("subsea",)),
    ("docs/audits/analytical-riser-regression.json", ("subsea",)),
    ("docs/audits/analytical-riser-regression.html", ("subsea",)),
    ("docs/bha_database.md", ("subsea",)),
    ("docs/domains/risers/worked-configurations/", ("contracts", "subsea")),
    ("scripts/corrosion/", ("specialized",)),
    ("docs/reports/modules/corrosion/", ("specialized",)),
    # The well_access module report pins the package; tests/well_access checks its numbers (#9673).
    ("docs/reports/modules/well_access/", ("marine-ops-other",)),
    # Domain records bind retained inputs and outputs checked by contracts tests.
    ("docs/domains/", ("contracts",)),
    ("docs/registry/", ("contracts", "workflows", "subsea", "asset-integrity")),
    # The FFS readiness page and its architecture map use both registry inputs.
    ("docs/registry/workflows.yaml", ("contracts", "workflows", "subsea", "asset-integrity", "capabilities")),
    ("docs/registry/workflows/", ("contracts", "workflows", "subsea", "asset-integrity", "capabilities")),
    ("docs/maps/", ("contracts",)),
    ("docs/development/example-test-policy.md", ("workflows",)),
    ("config/repo_structure.yml", ("contracts",)),
    ("scripts/maintenance/verify_repo_structure.py", ("contracts",)),
    ("src/digitalmodel/cathodic_protection/", ("cathodic-protection",)),
    ("src/digitalmodel/citations/", ("citations",)),
    (
        "src/digitalmodel/infrastructure/base_solvers/hydrodynamics/cathodic_protection.py",
        ("cathodic-protection",),
    ),
    # The OrcaFlex package is also exercised by the solver shard (#703).
    ("src/digitalmodel/orcaflex/", ("orcaflex", "orcaflex-solver")),
    ("src/digitalmodel/orcaflex/installation_analysis.py",
     ("orcaflex", "orcaflex-solver", "marine-ops-other", "workflows")),
    ("src/digitalmodel/visualization/agent_dashboard.py", ("workflows",)),
    ("src/digitalmodel/workflows/", ("workflows",)),
    ("src/digitalmodel/workflows/agents/orcaflex/", ("workflows", "orcaflex")),
    # The capabilities census SSOT and its builder live outside src/ and tests/,
    # so without these two entries an edit to the census would trigger no shard
    # at all -- the gap that let #1637 sit red for 15 days.
    ("docs/capability-map/", ("capabilities",)),
    ("scripts/capabilities/", ("capabilities",)),
    ("docs/api/hydro/short-horizon-motion-forecast.html", ("capabilities",)),
    ("tests/benchmarks/test_cp_benchmarks.py", ("cathodic-protection",)),
    (
        "tests/marine_ops/marine_engineering/test_cathodic_protection_dnv.py",
        ("cathodic-protection",),
    ),
    ("tests/orcaflex/test_mooring_design_citations.py", ("citations",)),
    ("tests/specialized/cathodic_protection/", ("cathodic-protection",)),
)
NO_DOMAIN_PATHS = (
    # Issue #1992, option 2: example demonstrations are explicitly non-gating.
    # Their tests remain collectable; external intake resources and stale golden
    # results must be repaired before assigning a gating shard. Policy and the
    # worked routing example: docs/development/example-test-policy.md.
    "examples/",
    # These paths are covered by CI harness tests or repo-wide
    # quality gates instead of the domain matrix.
    ".github/workflows/quality-gates.yml",
    "src/digitalmodel/workflows/automation/quality_gates.py",
    "tests/workflows/automation/test_quality_gates.py",
    "tests/marine_ops/marine_engineering/visualization/test_no_regression_traces.py",
)


@dataclass(frozen=True)
class Domain:
    """Represent one test shard and its owned paths."""

    name: str
    roots: tuple[str, ...]
    runner: str = "ubuntu-latest"


def normalize_root(root: str) -> str:
    """Normalize a repository-relative root."""
    root = root.strip()
    return root[2:] if root.startswith("./") else root


def parse_domains(domains_file: Path) -> list[Domain]:
    """Read shard roots from the ownership table."""
    domains: list[Domain] = []
    for raw_line in domains_file.read_text(encoding="utf-8").splitlines():
        line = raw_line.strip()
        if not line.startswith("|") or "`tests/" not in line:
            continue

        cells = [cell.strip() for cell in line.strip("|").split("|")]
        if len(cells) < 2:
            continue

        domain = cells[0]
        roots = tuple(normalize_root(root) for root in ROOT_RE.findall(cells[1]))
        if domain.lower() == "domain" or not roots:
            continue
        # The capabilities gate installs Chromium with Playwright 1.58.
        runner = "ubuntu-24.04" if domain == "capabilities" else "ubuntu-latest"
        domains.append(Domain(name=domain, roots=roots, runner=runner))

    if not domains:
        raise ValueError(
            f"No domains with backtick-wrapped tests/... roots found in {domains_file}"
        )
    return domains


def git_changed_files(base: str, head: str) -> list[str]:
    """List changed paths between two revisions."""
    result = subprocess.run(
        ["git", "diff", "--name-only", "--no-renames", "-z", base, head],
        check=True,
        text=True, encoding="utf-8",
        capture_output=True,
    )
    return [path for path in result.stdout.split("\0") if path]


def affected_rename_destinations(fork: str, base: str, changed: list[str]) -> list[str]:
    """Git can apply a pull request edit at a path renamed on the base."""
    result = subprocess.run(
        ["git", "diff", "--find-renames", "--diff-filter=R", "--name-status", "-z", fork, base],
        check=True, text=True, encoding="utf-8", capture_output=True,
    )
    # Each rename is a status, source and destination, all NUL-delimited.
    fields = result.stdout.split("\0")
    edited = set(changed)
    return [dest for src, dest in zip(fields[1::3], fields[2::3]) if src in edited]


def git_merge_base(base: str, head: str) -> str:
    """Return the fork point of ``head`` from ``base``; raise when there is none."""
    result = subprocess.run(
        ["git", "merge-base", base, head],
        check=True,
        text=True, encoding="utf-8",
        capture_output=True,
    )
    return result.stdout.strip()


def git_file_text(ref: str, path: str) -> str:
    """Read a tracked text file at a revision."""
    result = subprocess.run(
        ["git", "show", f"{ref}:{path}"],
        check=True,
        text=True, encoding="utf-8",
        capture_output=True,
    )
    return result.stdout


def extract_manifest_pins(
    payload: object, manifest_path: str, tracked_files: set[str]
) -> set[str]:
    """Find tracked paths used as JSON keys or path fields beside SHA-256 digests.

    Walk objects and lists at every depth. A digest may be the key's value or
    its value's ``sha256`` member. Resolve each key against the repository root
    and the manifest folder; retain both matches when ambiguous.
    """
    pins: set[str] = set()
    pending = [payload]
    while pending:
        item = pending.pop()
        if isinstance(item, list):
            pending.extend(item)
        elif isinstance(item, dict):
            entries = list(item.items())
            if isinstance(item.get("path"), str):
                entries.append((item["path"], item.get("sha256")))
            for key, value in entries:
                pending.append(value)
                digest = value.get("sha256") if isinstance(value, dict) else value
                if not isinstance(digest, str) or not SHA256_RE.fullmatch(digest):
                    continue
                for candidate in (
                    posixpath.normpath(key),
                    posixpath.normpath(posixpath.join(posixpath.dirname(manifest_path), key)),
                ):
                    if candidate in tracked_files:
                        pins.add(candidate)
    return pins


def git_record_pins(ref: str) -> dict[str, set[str]]:
    """Read record pins with one tree listing and one read per manifest.

    Manifest.json, basis.json and *.manifest.json are inspected without regard
    to case. Invalid JSON and files over 5 MB are skipped with a notice. Git
    errors propagate so the caller can select every shard. Blob sizes are
    checked before reading their contents.
    """
    result = subprocess.run(
        ["git", "ls-tree", "-r", "--name-only", "-z", ref],
        check=True,
        text=True, encoding="utf-8",
        capture_output=True,
    )
    tracked = set(result.stdout.split("\0")) - {""}
    records: dict[str, set[str]] = {}
    for path in sorted(tracked):
        if posixpath.basename(path).lower() not in {"manifest.json", "basis.json"} and not path.lower().endswith(
            ".manifest.json"
        ):
            continue
        size = subprocess.run(
            ["git", "cat-file", "-s", f"{ref}:{path}"],
            check=True, text=True, encoding="utf-8", capture_output=True,
        )
        if int(size.stdout) > MAX_MANIFEST_BYTES:
            print(f"Skipping record manifest {path!r}: exceeds 5 MB", file=sys.stderr)
            continue
        try:
            text = git_file_text(ref, path)
        except UnicodeError:
            print(f"Skipping record manifest {path!r}: invalid JSON encoding", file=sys.stderr)
            continue
        try:
            payload = json.loads(text)
        except (ValueError, RecursionError):
            print(f"Skipping record manifest {path!r}: invalid JSON", file=sys.stderr)
            continue
        pins = extract_manifest_pins(payload, path, tracked)
        if pins:
            records[path] = pins
    return records


def git_pinned_paths(ref: str) -> set[str]:
    """Read the union of retained record inputs and outputs at a revision."""
    return {pin for pins in git_record_pins(ref).values() for pin in pins}


def git_folder_readers(ref: str, folders: set[str]) -> dict[str, list[str]]:
    """Map each folder string to the test modules under tests/ that contain it.

    One ``git grep`` finds every test file holding any of the strings, and one
    ``git cat-file --batch`` reads those files. A file reads a folder when its
    bytes contain the folder string, as a per-folder ``git grep -F`` would
    find it (#5509). A folder string with a line break is not searched and
    gets no readers, so its record selects every shard. Git read failures
    propagate.
    """
    readers: dict[str, list[str]] = {folder: [] for folder in folders}
    searched = {folder for folder in folders if "\n" not in folder and "\r" not in folder}
    if not searched:
        return readers
    patterns = [arg for folder in sorted(searched) for arg in ("-e", folder)]
    result = subprocess.run(
        ["git", "grep", "-l", "-z", "-F", *patterns, ref, "--", "tests/"],
        check=False, text=True, encoding="utf-8", capture_output=True,
    )
    if result.returncode not in (0, 1):
        raise subprocess.CalledProcessError(result.returncode, result.args)
    candidates = [
        item.removeprefix(f"{ref}:") for item in result.stdout.split("\0")
        if item and (
            posixpath.basename(item).startswith("test_") and item.endswith(".py")
            or item.endswith("_test.py")
        )
    ]
    if not candidates:
        return readers
    batch = subprocess.run(
        ["git", "cat-file", "--batch"],
        input="".join(f"{ref}:{path}\n" for path in candidates).encode("utf-8"),
        check=True, capture_output=True,
    )
    output, offset = batch.stdout, 0
    for path in candidates:
        end = output.index(b"\n", offset)
        header = output[offset:end].split()
        if len(header) != 3 or header[1] != b"blob":
            raise subprocess.CalledProcessError(1, batch.args, output[offset:end])
        size = int(header[2])
        data = output[end + 1:end + 1 + size]
        offset = end + 2 + size
        for folder in searched:
            if folder.encode("utf-8") in data:
                readers[folder].append(path)
    return readers


def git_pinned_domains(ref: str, domains: list[Domain]) -> dict[str, set[str]]:
    """Route each record and its pins to contracts and its committed test readers.

    Discover readers by a fixed-string reference to the manifest folder under
    tests/. A root manifest uses its filename instead. Missing readers or readers
    without a known shard select every shard. Git read failures propagate.
    """
    all_names = {domain.name for domain in domains}
    routes: dict[str, set[str]] = {}
    records = git_record_pins(ref)
    folders = {posixpath.dirname(manifest) or manifest for manifest in records}
    readers_of = git_folder_readers(ref, folders)
    for manifest, pins in records.items():
        readers = readers_of[posixpath.dirname(manifest) or manifest]
        names = {"contracts"}
        for reader in readers:
            owners = mapped_domain_names(reader) or {
                domain.name for domain in domains for root in domain.roots
                if path_matches_root(reader, root)
            }
            names.update(owners or all_names)
        if not readers or not names <= all_names:
            names = all_names
        for path in pins | {manifest}:
            routes.setdefault(path, set()).update(names)
    return routes


def is_exact_full_matrix_path(path: str) -> bool:
    """Identify the single files that always require every shard."""
    return (path[2:] if path.startswith("./") else path) in FULL_MATRIX_PATHS


def is_full_matrix_trigger(path: str) -> bool:
    """Identify changes that require every shard."""
    normalized = path[2:] if path.startswith("./") else path
    return normalized in FULL_MATRIX_PATHS or any(
        normalized.startswith(prefix) for prefix in FULL_MATRIX_PREFIXES
    )


def load_src_routes(path: Path = SRC_ROUTES_FILE) -> SrcRoutes:
    """Read the measured source routes; a missing or malformed table routes nothing.

    A unit listed under ``unrouted`` maps to ``None``: it is known and keeps the
    full matrix, so a routed parent folder does not apply to it.
    """
    prefix = FULL_MATRIX_PREFIXES[0]
    try:
        payload = json.loads(path.read_text(encoding="utf-8"))
        routes, unrouted = payload["routes"], payload.get("unrouted", {})
        if not isinstance(routes, dict) or not isinstance(unrouted, dict):
            return {}
        table: SrcRoutes = {key: None for key in unrouted}
        for key, names in routes.items():
            if (not isinstance(names, list) or not names
                    or not all(isinstance(name, str) for name in names)):
                return {}
            table[key] = tuple(names)
        if not all(isinstance(key, str) and key.startswith(prefix) for key in table):
            return {}
        return table
    except (OSError, ValueError, KeyError, TypeError, AttributeError):
        return {}


def src_route_names(path: str, routes: SrcRoutes, known: set[str]) -> set[str] | None:
    """Return the shards that read a source path, or ``None`` when it has no route.

    The deepest listed unit decides: ``<package>/<subfolder>/`` before
    ``<package>/``, and a top-level module by its file name. ``None`` means the
    caller keeps the full matrix: the unit is unlisted, listed as unrouted, or
    its row names a shard the domains file does not have.
    """
    normalized = path[2:] if path.startswith("./") else path
    prefix = FULL_MATRIX_PREFIXES[0]
    if not normalized.startswith(prefix):
        return None
    parts = normalized[len(prefix):].split("/")
    if len(parts) == 1:
        candidates = [prefix + parts[0]]
    else:
        candidates = [f"{prefix}{parts[0]}/"]
        if len(parts) > 2:
            candidates.insert(0, f"{prefix}{parts[0]}/{parts[1]}/")
    for candidate in candidates:
        if candidate in routes:
            names = routes[candidate]
            if names is None or not set(names) <= known:
                return None
            return set(names)
    return None


def package_data_source_path(item: str) -> str | None:
    """Translate a package-data entry into the source path it ships from.

    A glob keeps its literal leading folders and becomes a folder path
    (``orcaflex/data/*.yml`` -> ``src/digitalmodel/orcaflex/data/``); a literal
    entry becomes a file path. ``None`` means the entry cannot be placed: it is
    empty, absolute, escapes the package, uses a backslash or has no literal
    folder, so the caller keeps the full matrix.
    """
    normalized = item[2:] if item.startswith("./") else item
    if not normalized or "\\" in normalized or normalized.startswith("/"):
        return None
    normalized = posixpath.normpath(normalized)
    if normalized in (".", "..") or normalized.startswith("../"):
        return None
    parts = normalized.split("/")
    literal: list[str] = []
    for part in parts:
        if any(char in part for char in "*?["):
            break
        literal.append(part)
    if not literal:
        return None
    prefix = FULL_MATRIX_PREFIXES[0]
    if len(literal) == len(parts):
        return prefix + normalized
    return prefix + "/".join(literal) + "/"


def package_data_item_names(
    item: str, src_routes: SrcRoutes | None, known: set[str] | frozenset[str]
) -> set[str] | None:
    """Resolve a package-data entry like a changed source path, or return ``None``.

    Hand-written rows that contain the translated path decide first, as for a
    source file. Rows below a translated folder are unioned with whatever
    decides the folder itself, because the glob may match files under them.
    Without a containing row, the measured route of the folder and of every
    measured unit below it are unioned; any unrouted or unknown unit keeps the
    full matrix.
    """
    path = package_data_source_path(item)
    if path is None:
        return None
    is_folder = path.endswith("/")
    below: set[str] = set()
    if is_folder:
        for root, names in DOMAIN_PATHS:
            if root != path and root.startswith(path):
                below.update(names)
    containing = mapped_domain_names(path)
    if containing:
        return containing | below
    if is_exact_full_matrix_path(path) or not src_routes:
        return None
    routed = src_route_names(path, src_routes, set(known))
    if routed is None:
        return None
    if is_folder:
        for key in src_routes:
            if key != path and key.startswith(path):
                key_names = src_route_names(key, src_routes, set(known))
                if key_names is None:
                    return None
                routed |= key_names
    return routed | below


def without_setuptools_package_data(payload: dict) -> dict:
    """Copy project configuration without package-data entries."""
    comparable = copy.deepcopy(payload)
    tool_config = comparable.get("tool")
    if not isinstance(tool_config, dict):
        return comparable

    setuptools_config = tool_config.get("setuptools")
    if isinstance(setuptools_config, dict):
        package_data = setuptools_config.get("package-data")
        # Only the digitalmodel entries are routed; any other key stays in the
        # comparison, so a change to it keeps the full matrix.
        if isinstance(package_data, dict):
            package_data.pop("digitalmodel", None)
    return comparable


def digitalmodel_package_data(payload: dict) -> set[str]:
    """Extract package-data patterns from project configuration."""
    tool_config = payload.get("tool")
    if not isinstance(tool_config, dict):
        return set()
    setuptools_config = tool_config.get("setuptools")
    if not isinstance(setuptools_config, dict):
        return set()
    package_data = setuptools_config.get("package-data")
    if not isinstance(package_data, dict):
        return set()

    entries = package_data.get("digitalmodel", [])
    if isinstance(entries, str):
        entries = [entries]
    if not isinstance(entries, list):
        return set()
    return {str(entry) for entry in entries}


def scoped_pyproject_domains(
    base: str,
    head: str,
    *,
    src_routes: SrcRoutes | None = None,
    known: set[str] | frozenset[str] = frozenset(),
) -> set[str] | None:
    """Resolve package-data-only changes or request the full matrix.

    An unreadable or invalid file at either revision, a change outside the
    digitalmodel package-data entries, an edit that changes no entry (a comment
    or reorder) and an entry that cannot be routed all return ``None``.
    """
    try:
        base_payload = tomllib.loads(git_file_text(base, PYPROJECT_PATH))
        head_payload = tomllib.loads(git_file_text(head, PYPROJECT_PATH))
    except (subprocess.CalledProcessError, UnicodeError, tomllib.TOMLDecodeError):
        return None

    if without_setuptools_package_data(base_payload) != without_setuptools_package_data(
        head_payload
    ):
        return None

    changed_items = digitalmodel_package_data(base_payload) ^ digitalmodel_package_data(
        head_payload
    )
    if not changed_items:
        return None
    domain_names: set[str] = set()
    for item in changed_items:
        item_domain_names = package_data_item_names(item, src_routes, known)
        if item_domain_names is None:
            return None
        domain_names.update(item_domain_names)
    return domain_names


def mapped_config_domain_names(
    path: str,
    base: str | None,
    head: str | None,
    *,
    src_routes: SrcRoutes | None = None,
    known: set[str] | frozenset[str] = frozenset(),
) -> set[str] | None:
    """Resolve configuration changes with revision-aware routing."""
    normalized = path[2:] if path.startswith("./") else path
    if normalized != PYPROJECT_PATH or not base or not head:
        return None
    return scoped_pyproject_domains(base, head, src_routes=src_routes, known=known)


def mapped_domain_names(path: str) -> set[str]:
    """Union the explicit routes matching a path."""
    names: set[str] = set()
    for domain_path, domain_names in DOMAIN_PATHS:
        if path_matches_root(path, domain_path):
            names.update(domain_names)
    return names


def is_no_domain_path(path: str) -> bool:
    """Identify paths covered outside the domain matrix."""
    return any(
        path_matches_root(path, ignored_path) for ignored_path in NO_DOMAIN_PATHS
    )


def is_test_path(path: str) -> bool:
    """Changed pytest modules and collection hooks under the test tree."""
    path = normalize_root(path)
    name = posixpath.basename(path)
    return (path.startswith("tests/") and name.endswith(".py")
            and (name.startswith("test_") or name.endswith("_test.py") or name == "conftest.py"))


def path_matches_root(path: str, root: str) -> bool:
    """Match an exact file or a directory prefix."""
    normalized_path = path[2:] if path.startswith("./") else path
    normalized_root = root.rstrip("/")
    if root.endswith("/"):
        return normalized_path.startswith(root)
    return normalized_path == normalized_root


def package_document_domains(path: str, domains: list[Domain]) -> set[str] | None:
    """Resolve package documentation owners; use every shard if unresolved.

    Args:
        path: Repository-relative changed path.
        domains: Domains parsed from the test ownership table.

    Returns:
        Selected names, or None for paths outside package documentation.
    """
    normalized = normalize_root(path)
    parts = Path(normalized).parts
    if (not normalized.startswith("src/digitalmodel/")
            or "docs" not in parts[2:-1] or Path(normalized).suffix == ".py"):
        return None
    all_names = {domain.name for domain in domains}
    try:
        import yaml
    except ImportError:
        return all_names
    registry = Path(__file__).resolve().parents[2] / "docs/registry/module-routing.yaml"
    try:
        entries = yaml.safe_load(registry.read_text(encoding="utf-8"))["modules"]
        matches = [entry for entry in entries
                   if path_matches_root(normalized, entry["entry_point"])]
        entry = max(matches, key=lambda item: len(item["entry_point"]))
        key_tests = entry["key_tests"]
        if not isinstance(key_tests, list) or not key_tests:
            return all_names
        names = {"contracts"}
        for test_root in key_tests:
            if not isinstance(test_root, str) or test_root == "tests/":
                return all_names
            relative = normalized[len(entry["entry_point"]):].split("/docs/", 1)[0]
            candidate = test_root + relative + "/" if test_root.endswith("/") else test_root
            owners = mapped_domain_names(test_root) or {
                domain.name for domain in domains for root in domain.roots
                if path_matches_root(candidate, root)
            } or {
                domain.name for domain in domains for root in domain.roots
                if path_matches_root(test_root, root) or path_matches_root(root, test_root)
            }
            if not owners or not owners <= all_names:
                return all_names
            names.update(owners)
        return names if names <= all_names else all_names
    except (OSError, ValueError, KeyError, TypeError, yaml.YAMLError):
        return all_names


def touched_domains(
    changed_files: list[str],
    domains: list[Domain],
    base: str | None = None,
    head: str | None = None,
    pinned_paths: set[str] | None = None,
    pinned_domains: dict[str, set[str]] | None = None,
    src_routes: SrcRoutes | None = None,
) -> list[Domain]:
    """Select the union of shards affected by changed paths."""
    selected_names: set[str] = set()
    known_names = {domain.name for domain in domains}
    for path in changed_files:
        if pinned_domains:
            selected_names.update(pinned_domains.get(normalize_root(path), set()))
        # A pin adds record tests even for paths otherwise handled outside the matrix.
        if pinned_paths and normalize_root(path) in pinned_paths:
            selected_names.add("contracts")
        if is_no_domain_path(path):
            continue

        documentation_names = package_document_domains(path, domains)
        if documentation_names is not None:
            selected_names.update(documentation_names)
            continue

        config_domain_names = mapped_config_domain_names(
            path, base, head, src_routes=src_routes, known=known_names
        )
        if config_domain_names is not None:
            selected_names.update(config_domain_names)
            continue

        domain_names = mapped_domain_names(path)
        if domain_names:
            selected_names.update(domain_names)
            continue
        if src_routes and not is_exact_full_matrix_path(path):
            routed_names = src_route_names(path, src_routes, known_names)
            if routed_names is not None:
                selected_names.update(routed_names)
                continue
        if is_full_matrix_trigger(path):
            return domains

        owners = {domain.name for domain in domains
                  if any(path_matches_root(path, root) for root in domain.roots)}
        if not owners and is_test_path(path):
            return domains
        selected_names.update(owners)

    if "contracts" in selected_names and not any(d.name == "contracts" for d in domains):
        return domains
    return [domain for domain in domains if domain.name in selected_names]


def longest_first(domains: list[Domain], owners: Path, timings: Path) -> list[Domain]:
    """Use recorded JUnit seconds for priority only. Never infer coverage from timings."""
    if not owners.is_file() or not timings.is_file():
        return domains
    shards = tomllib.loads(owners.read_text(encoding="utf-8"))["shards"]
    seconds = json.loads(timings.read_text(encoding="utf-8"))

    def estimate(domain: Domain) -> float:
        files = shards.get(domain.name, {}).get("tests", [])
        return sum(seconds.get(path, 0.0) for path in files)

    return sorted(domains, key=estimate, reverse=True)


def matrix_for(domains: list[Domain]) -> dict[str, list[dict[str, str]]]:
    """Build the hosted matrix payload."""
    return {
        "include": [
            {"domain": domain.name, "runner": domain.runner} for domain in domains
        ]
    }


def parse_args(argv: list[str]) -> argparse.Namespace:
    """Parse detector command-line arguments."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--domains-file", type=Path, default=Path("tests/DOMAINS.md"))
    parser.add_argument("--mode", choices=("full", "touched"), required=True)
    parser.add_argument("--longest-first", action="store_true",
                        help="order the matrix by recorded test seconds per domain")
    parser.add_argument("--base")
    parser.add_argument("--head")
    parser.add_argument(
        "--output-format", choices=("json-matrix", "list"), default="json-matrix"
    )
    parser.add_argument(
        "--on-missing-base",
        choices=("error", "full"),
        default="error",
        help=(
            "Behavior when the base SHA is unreachable (zero-SHA new branch or "
            "force-push pruned history). 'error' (default) hard-fails with exit 2; "
            "'full' fails SAFE to the full matrix."
        ),
    )
    parser.add_argument(
        "--diff-from",
        choices=("base", "merge-base"),
        default="base",
        help=(
            "Start of the comparison. 'base' (default) compares --base with --head "
            "directly, which is right for a push (before and after on one line of "
            "history). 'merge-base' compares the fork point of --head from --base "
            "with --head, so a pull request that is behind its base selects only "
            "the shards its own change touches, not everything the base gained."
        ),
    )
    parser.add_argument(
        "--src-routes",
        type=Path,
        default=SRC_ROUTES_FILE,
        help=(
            "Measured source routes (default: the table beside this script). A "
            "missing or malformed file routes nothing: every source change keeps "
            "the full matrix."
        ),
    )
    args = parser.parse_args(argv)
    if args.mode == "touched" and (not args.base or not args.head):
        parser.error("--mode touched requires --base and --head")
    return args


def main(argv: list[str] | None = None) -> int:
    """Print selected shards in matrix or list form."""
    args = parse_args(argv or sys.argv[1:])
    try:
        domains = parse_domains(args.domains_file)
        if args.mode == "full":
            selected = domains
        else:
            try:
                # The comparison start is separate from --base: record routes below
                # are still read at the base tip, whose records the merged tree holds.
                diff_start = args.base
                if args.diff_from == "merge-base":
                    # No common ancestor is handled like an unreachable base below.
                    diff_start = git_merge_base(args.base, args.head)
                changed = git_changed_files(diff_start, args.head)
                if changed and diff_start != args.base:
                    changed.extend(affected_rename_destinations(diff_start, args.base, changed))
            except subprocess.CalledProcessError:
                # Base SHA unreachable: zero-SHA new branch or force-push pruned
                # history. Fail SAFE to the full matrix when asked; otherwise let
                # the catch-all below preserve the historical exit-2 behavior.
                if args.on_missing_base == "full":
                    selected = domains
                else:
                    raise
            else:
                try:
                    pin_domains: dict[str, set[str]] = {}
                    for ref in dict.fromkeys((args.base, diff_start, args.head)):
                        for path, names in git_pinned_domains(ref, domains).items():
                            pin_domains.setdefault(path, set()).update(names)
                except (subprocess.CalledProcessError, OSError):
                    print("Could not read record pins; selecting full matrix", file=sys.stderr)
                    selected = domains
                else:
                    selected = touched_domains(
                        changed,
                        domains,
                        diff_start,
                        args.head,
                        pinned_domains=pin_domains,
                        src_routes=load_src_routes(args.src_routes),
                    )
    except Exception as exc:
        print(f"detect_touched_domains.py: {exc}", file=sys.stderr)
        return 2

    if args.output_format == "json-matrix":
        if args.longest_first:
            selected = longest_first(selected, args.domains_file.with_name("OWNERS.toml"),
                                     Path(__file__).with_name("test_durations.json"))
        print(json.dumps(matrix_for(selected), separators=(",", ":")))
    else:
        for domain in selected:
            print(domain.name)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
