# ABOUTME: digitalmodel-bound run_workflow() — drives digitalmodel's #3307-embeddable
# ABOUTME: engine, reusing the SHARED assetutilities ResultEnvelope contract (#3285).
"""Deterministic, in-process workflow runner for digitalmodel.

``run_workflow(workflow_id, params=None, cfg=None, verify_reproducible=False)``
returns a typed :class:`assetutilities.workflow_api.ResultEnvelope`.

This is the per-repo runner the re-locked #3282 contract calls for: each adopting
repo provides its own ``run_workflow`` that drives ITS engine + resolves ITS
registry, while REUSING (never redefining) the shared ``ResultEnvelope`` +
``ResultLocator`` + ``extract_result`` + hashing/provenance helpers imported from
assetutilities. Two digitalmodel-specific bindings:

* it drives ``digitalmodel.engine.engine(cfg=..., embed=True, root_folder=, log_to_file=False)``
  (the workspace-hub#3307 embed path), and resolves a BARE single-registry id in
  digitalmodel's own ``docs/registry/workflows.yaml`` (cross-repo ``repo:id@version``
  resolution is #3284-owned and out of scope here);
* it stamps ``code_version("digitalmodel")`` and lifts any DNV/API ``citations``
  sidecar from an ``in_memory`` payload into ``provenance.standard_revisions``.

All result + log writes land under a ``tempfile.mkdtemp()`` root. Successful
runs remove it after hashing; failed runs retain inputs and partial outputs for
diagnosis, with the location included in exception notes and error warnings.
Repository and example directories remain untouched.
"""

from __future__ import annotations

import copy
import hashlib
import json
import shutil
import tempfile
from functools import partial
from pathlib import Path, PureWindowsPath

import yaml

from assetutilities.common.update_deep import update_deep_dictionary
from assetutilities.workflow_api import (
    ResultEnvelope,
    ResultLocator,
    extract_result,
)
from assetutilities.workflow_api.envelope import (
    canonical_input,
    compute_reproducible,
    make_provenance,
    result_hash,
    utc_now_iso,
)

from digitalmodel.common.validate import positive
from digitalmodel.workflow_registry import load_registry, registry_path

PACKAGE_NAME = "digitalmodel"

# These routers select different registered workflows by a field in their block.
_WORKFLOW_SELECTORS = {
    "code_check": "code",
    "riser_screening": "code",
    "naval_arch": "calculation",
    "geotechnical": "calculation",
    "parametric_query": "atlas",
    "parametric_run": "target_basename",
}


def _repo_root() -> Path:
    # runner.py -> workflow_api -> digitalmodel -> src -> <repo root>
    return Path(__file__).resolve().parents[3]


def resolve_registry_row(workflow_id: str) -> dict:
    """Resolve a BARE in-repo id against digitalmodel's registry (fail-closed).

    Cross-repo ``repo:id@version`` resolution is #3284-owned and intentionally not
    handled here. When several rows share an id, prefer the one flagged
    ``latest: true``, else the first.
    """
    rows = [
        row
        for row in load_registry().get("workflows", [])
        if row.get("id") == workflow_id
    ]
    if not rows:
        raise KeyError(
            f"unknown workflow_id '{workflow_id}' (not in {registry_path()})"
        )
    for row in rows:
        if row.get("latest") is True:
            return row
    return rows[0]


def lookup_row_for_cfg(cfg: dict) -> dict | None:
    basename = cfg.get("basename")
    if not basename:
        return None
    for row in load_registry().get("workflows", []):
        if row.get("basename") == basename or row.get("id") == basename:
            return row
    return None


def resolve_example_path(rel_input: str) -> Path:
    return _repo_root() / rel_input


def build_cfg(row: dict, params: dict | None) -> dict:
    """Build the run cfg from a registry row + caller params (params win)."""
    cfg: dict = {"basename": row["basename"]}
    input_rel = row.get("input")
    if input_rel:
        with open(resolve_example_path(input_rel)) as fh:
            example_cfg = yaml.safe_load(fh) or {}
        cfg = update_deep_dictionary(cfg, example_cfg)
    if params:
        cfg = update_deep_dictionary(cfg, copy.deepcopy(params))
    return cfg


def _standard_revisions_from_payload(payload: dict) -> list:
    """Lift a DNV/API ``citations`` sidecar (in_memory payload) into provenance.

    The mooring-MBL route carries an ABS ``citations`` list; surface each as
    a ``standard_revisions`` entry. Absent/empty (e.g. standalone mode without a
    wiki tree) yields ``[]`` -- never raises.
    """
    if not isinstance(payload, dict) or payload.get("kind") != "in_memory":
        return []
    value = payload.get("value")
    if not isinstance(value, dict):
        return []
    revisions = []
    for citation in value.get("citations", []) or []:
        if isinstance(citation, dict):
            revisions.append(
                {
                    "code_id": citation.get("code_id"),
                    "publisher": citation.get("publisher"),
                    "revision": citation.get("revision"),
                    "section": citation.get("section"),
                }
            )
    return revisions


def _snapshot_input(cfg: dict) -> tuple[bytes, str]:
    """Freeze canonical bytes and their digest before execution can change input."""
    raw_input = canonical_input(cfg).encode("utf-8")
    return raw_input, hashlib.sha256(raw_input).hexdigest()


def _retain_failure(
    root: str, snapshot: tuple[bytes, str], phase: str, exc: BaseException,
) -> None:
    """Record failure metadata without masking the original exception.

    The shared canonical input excludes volatile top-level configuration keys.
    Metadata is separate from engine output and is created only after failure,
    so it cannot enter successful file-result discovery or hashing.
    """
    exc.add_note(f"Workflow evidence retained at {root}")
    try:
        metadata = Path(root) / ".workflow-evidence"
        metadata.mkdir()
        raw_input, ihash = snapshot
        (metadata / "input.json").write_bytes(raw_input)
        record = {
            "status": "failed", "phase": phase,
            "input_hash": ihash,
        }
        (metadata / "failure.json").write_text(
            json.dumps(record, sort_keys=True), encoding="utf-8"
        )
    except Exception as error:
        exc.add_note(f"Failure metadata could not be recorded ({type(error).__name__})")


# Routers resolve these against the working folder, so they are rebased onto the root.
_REBASED_OUTPUTS = frozenset({"output_dir", "output_path", "output_file", "result_folder"})
# These must be present as text whenever their key is given.
_FILE_OUTPUTS = frozenset({"summary_json", "line_tensions_csv", "data_sheet_html"})
_REQUIRED_TEXT_OUTPUTS = _FILE_OUTPUTS | {"output_directory"}


def _is_destination(parent: str | None, key: str) -> bool:
    """Name every output field of the registered examples by one rule.

    Any text under an ``output`` or ``outputs`` block (summary, CSV, HTML,
    Markdown, JSON and directory fields), any key starting with ``output``
    and a parametric ``manifest`` is a destination.
    """
    return (
        parent in {"output", "outputs"}
        or key.startswith("output")
        or key in _FILE_OUTPUTS
        or key == "manifest"
    )


def _relative_destination(key: str, child: object, context: dict) -> str:
    """Render a text or Path destination once against the input mapping.

    Return nonblank relative text without traversal or templates that could
    be expanded again by configure_embed.
    """
    if isinstance(child, Path):
        child = str(child)
    if not isinstance(child, str):
        raise ValueError(f"{key} requires a relative path")
    if "{" in child:
        from assetutilities.common.yml_utilities import resolve_placeholders

        child = resolve_placeholders(child, context=context)
        if any(mark in child for mark in ("{{", "{%", "{#")):
            raise ValueError(f"{key} contains an unresolved placeholder")
    if not child.strip() or "\x00" in child:
        raise ValueError(f"{key} requires a relative path")
    path = PureWindowsPath(child)
    if path.anchor or ".." in path.parts:
        raise ValueError(f"{key} must stay inside the workflow directory")
    if key in _FILE_OUTPUTS and not path.name.strip():
        raise ValueError(f"{key} must name a file")
    return child


def _confine_outputs(
    value, root: Path, parent: str | None = None, *, context: dict | None = None,
) -> None:
    """Walk a copied configuration and keep every destination under the root.

    Destination strings and Paths, including list or tuple entries, become
    relative text after one expansion against the original configuration.
    The routers resolve them under the absolute embed root. Summary, tension, data sheet
    and output-directory fields require text or a Path. ``output_dir``,
    ``output_path``, ``output_file`` and ``result_folder`` accept text or
    Path objects and are rewritten as absolute paths inside the root.
    Booleans such as ``overwrite.output`` and nested mappings are not paths.
    """
    if context is None:
        context = value if isinstance(value, dict) else {}
    if isinstance(value, dict):
        for key, child in value.items():
            key = str(key)
            destination = _is_destination(parent, key)
            if (key in _REBASED_OUTPUTS or key in _REQUIRED_TEXT_OUTPUTS
                    or (parent == "outputs" and key == "directory")
                    or (destination and isinstance(child, (str, Path)))):
                path = _relative_destination(key, child, context)
                if key in _REBASED_OUTPUTS:
                    absolute = (root / path).resolve()
                    if not absolute.is_relative_to(root):
                        raise ValueError(f"{key} must stay inside the workflow directory")
                    path = str(absolute)
                value[key] = path
            elif destination and isinstance(child, (list, tuple)):
                items = []
                for item in child:
                    if isinstance(item, (str, Path)):
                        item = _relative_destination(key, item, context)
                    else:
                        _confine_outputs(item, root, key, context=context)
                    items.append(item)
                value[key] = tuple(items) if isinstance(child, tuple) else items
            else:
                _confine_outputs(child, root, key, context=context)
    elif isinstance(value, (list, tuple)):
        for item in value:
            _confine_outputs(item, root, parent, context=context)


def _run_once(
    cfg: dict, locator: ResultLocator, *, snapshot: tuple[bytes, str] | None = None,
    diffraction_file: str | None = None,
):
    """Run a configuration mapping with a file or in-memory result locator.

    Require emitted files or a non-null declared value before hashing.
    A registered diffraction file is a basename in the resolved relative directory
    with a positive byte count. Solves also require a completed run.
    An optional snapshot holds the original input bytes and their digest.
    """
    # Imported lazily -- the digitalmodel engine import is heavy.
    from digitalmodel.engine import engine

    if snapshot is None:
        snapshot = _snapshot_input(cfg)
    root = tempfile.mkdtemp(prefix="dmwf_")
    phase = "engine"
    try:
        isolated = copy.deepcopy(cfg)
        _confine_outputs(isolated, Path(root).resolve(), context=cfg)
        expected = None
        if diffraction_file is not None:
            directory = isolated["diffraction"].get("output_directory", ".")
            expected = (Path(directory) / diffraction_file).as_posix()
        cfg_base = engine(
            cfg=isolated,
            embed=True,
            root_folder=root,
            log_to_file=False,
        )
        phase = "extraction"
        payload, warns = extract_result(cfg_base, locator, root)
        if locator.kind == "in_memory" and payload.get("value") is None:
            raise ValueError(f"Missing declared workflow result {locator.key!r}")
        if locator.kind == "files" and not payload.get("outputs"):
            raise ValueError("Missing workflow file results in the run directory")
        if expected is not None:
            settings = cfg["diffraction"]
            if (settings.get("operation", "convert_spec").startswith("run_")
                    and cfg_base["diffraction"].get("run_status") != "completed"):
                raise ValueError(f"No completed solve for {expected}")
            output = next(
                (item for item in payload["outputs"] if item.get("relative_path") == expected),
                None,
            )
            if output is None:
                raise ValueError(f"Missing declared diffraction result {expected}")
            positive(f"{expected} size in bytes", output.get("size"))
        phase = "hashing"
        rhash = result_hash(payload)
    except BaseException as exc:
        _retain_failure(root, snapshot, phase, exc)
        raise
    else:
        shutil.rmtree(root, ignore_errors=True)
        return payload, warns, rhash


def run_workflow(
    workflow_id: str | None = None,
    params: dict | None = None,
    cfg: dict | None = None,
    verify_reproducible: bool = False,
) -> ResultEnvelope:
    """Run a digitalmodel registry workflow in-process; return a typed ResultEnvelope.

    Supply a registered string ID or an inline configuration dictionary,
    optional dictionary overrides and a boolean reproducibility flag. Named
    workflows retain their registered calculation, code or operation after
    overrides. Inline dictionaries are copied before merging.

    Fail-closed: an unknown id or a router exception is returned as a
    ``status="error"`` envelope, never raised.
    """
    wid = workflow_id if isinstance(workflow_id, str) else "(inline-cfg)"
    ihash = None
    try:
        if workflow_id is not None and not isinstance(workflow_id, str):
            raise TypeError("workflow_id must be a registered string")
        if cfg is not None and not isinstance(cfg, dict):
            raise TypeError("cfg must be a dictionary")
        if params is not None and not isinstance(params, dict):
            raise TypeError("params must be a dictionary")
        if not isinstance(verify_reproducible, bool):
            raise TypeError("verify_reproducible must be boolean")

        if workflow_id is None and cfg is None:
            raise ValueError("Supply a workflow_id or cfg")
        row = resolve_registry_row(workflow_id) if workflow_id is not None else lookup_row_for_cfg(cfg)
        example = build_cfg(row, None) if workflow_id is not None else None
        # Keep the registry example independent of both caller-controlled inputs.
        cfg = copy.deepcopy(cfg if cfg is not None else example)
        basename = cfg.get("basename")
        if not isinstance(basename, str) or not basename.strip():
            raise ValueError("cfg requires a nonempty basename")
        if row and basename != row["basename"]:
            raise ValueError(f"Workflow {row['id']} requires basename {row['basename']!r}")
        if params:
            cfg = update_deep_dictionary(cfg, copy.deepcopy(params))
            if not isinstance(cfg.get("basename"), str) or cfg["basename"] != basename:
                raise ValueError("params cannot change the workflow basename")
        locator = ResultLocator.from_row(row) if row else ResultLocator.default_for(cfg)

        if example is not None and basename in _WORKFLOW_SELECTORS:
            key = _WORKFLOW_SELECTORS[basename]
            expected = example[basename][key]
            block = cfg.get(basename)
            actual = block.get(key) if isinstance(block, dict) else None
            if not isinstance(actual, str) or actual != expected:
                raise ValueError(f"{wid} requires {basename}.{key} = {expected!r}")
        if example is not None and basename == "sn_curve":
            # The router gives a list precedence over a single curve.
            comparison = cfg.get("sn_curve", {}).get("curve_ids") is not None
            if comparison != ("curve_ids" in example["sn_curve"]):
                raise ValueError(f"{wid} requires the registered S-N curve mode")
        if example is not None and basename == "API579":
            codes = example["Design"][0]["Code"]
            if not cfg.get("Design") or any(case.get("Code") != codes for case in cfg["Design"]):
                raise ValueError(f"{wid} requires the registered pipe design code")

        diffraction_file = None
        if example is not None and basename == "diffraction":
            registered = example["diffraction"]
            # The shared basename cannot distinguish preparation from a solve.
            settings = cfg.get("diffraction")
            if not isinstance(settings, dict):
                raise ValueError(f"{wid} requires diffraction settings")
            operation = settings.get("operation", "convert_spec")
            if not isinstance(operation, str) or operation != registered["operation"]:
                raise ValueError(f"{wid} requires operation {registered['operation']!r}")
            solving = operation.startswith("run_")
            expected_solver = operation.removeprefix("run_") if solving else registered["solver"]
            solver = settings.get("solver", expected_solver if solving else "all")
            if not isinstance(solver, str) or solver.lower() != expected_solver:
                raise ValueError(f"{wid} requires solver {expected_solver!r}")
            if solving and settings.get("dry_run", False) is not False:
                raise ValueError(f"{wid} requires a real solve")
            # The CLI also lists its input dump, which embed extraction excludes.
            (diffraction_file,) = (
                Path(path).name for path in row["outputs"]
                if Path(path).name != Path(row["input"]).name
            )

        snapshot = _snapshot_input(cfg)
        ihash = snapshot[1]
        run = partial(_run_once, cfg, locator, snapshot=snapshot, diffraction_file=diffraction_file)
        payload, warns, rhash = run()
        repro = compute_reproducible(lambda: run()[2], rhash, verify_reproducible)
        return ResultEnvelope(
            workflow_id=wid,
            status="ok",
            result=payload,
            provenance=make_provenance(
                ihash,
                package_name=PACKAGE_NAME,
                standard_revisions=_standard_revisions_from_payload(payload),
                data_as_of=utc_now_iso(),
            ),
            determinism={"result_hash": rhash, "reproducible": repro},
            confidence=None,
            warnings=warns,
        )
    except Exception as exc:  # fail-closed -> error envelope, never a raw traceback
        return ResultEnvelope(
            workflow_id=wid,
            status="error",
            result={},
            provenance=make_provenance(ihash, package_name=PACKAGE_NAME),
            determinism={"result_hash": None, "reproducible": None},
            confidence=None,
            warnings=[str(exc), *getattr(exc, "__notes__", [])],
        )
