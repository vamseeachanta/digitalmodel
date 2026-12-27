"""Native parallel OrcaFlex runner: N worker processes, one licence per worker.

Each model requests one native thread by default. The process count times
the configured threads per model must fit the host CPU count. This limits
requested solver threads and does not measure process-tree CPU usage.

No queue service. The caller passes a list of cases and an *adapter* (``"module:attribute"``) that
knows how to build a text-YAML model for a case and what to extract from the result. Per case, a
worker:

1. builds the model (``adapter.build(case, model_dir) -> master.yml``) and hashes the input
   (the selected relative master path, every model file and the canonical case JSON);
2. loads it with the requested solver thread count, applies ``adapter.prepare(model, case)`` if present, and solves
   statics (``adapter.statics(model, case)`` if present, else ``CalculateStatics``) and, for
   ``analysis == "dynamics"``, the simulation;
3. saves the result (``.sim``), **reopens it** and verifies its state (static state, or a completed
   simulation that reached its stop time) - plan Section 8 "reopen-and-verify";
4. extracts the required channels from the *reopened* result (``adapter.extract``) to a compact
   JSON results file with its SHA-256;
5. records timings per step, CPU time, the configured pin, the OrcaFlex DLL version and the digests;
   for dynamics also ``simulated_s`` (``CurrentTime - StartTime`` after the run, finite and positive)
   and ``wall_s_per_simulated_s``; ``sim_sha256`` is the digest of the saved end image.

The ``.sim`` file is kept locally (referenced by its digest) or deleted after verification.
A failed attempt deletes nothing: its built model and any partial ``.sim`` move to
``<out_dir>/failed/<case>/attempt-<n>`` (``failed_evidence`` in the ledger record) before a retry rebuilds
``work/<case>``.

Retry policy (owner decision W306): at most ``max_attempts`` per case, and only for infrastructure
faults (licence, file I/O, a result that will not reopen); never for statics divergence, a failed or
unstable simulation, a verification or extraction failure, a model-build error, or an adapter's
``CaseFailed`` (a definite failure with its own status, e.g. a non-physical static state). A batch stops
(cases not yet submitted become ``not_run``, running ones finish) on solver version drift, two consecutive licence
faults, or when more than 5 % of the batch has failed.

Every attempt is appended to ``<out_dir>/ledger.jsonl``.
"""

from __future__ import annotations

import datetime as dt
import hashlib
import importlib
import json
import math
import os
import re
import shutil
import time
from collections import deque
from concurrent.futures import FIRST_COMPLETED, Future, ProcessPoolExecutor, wait
from concurrent.futures.process import BrokenProcessPool
from pathlib import Path
from typing import Any, Iterable

import yaml

from digitalmodel.common.validate import finite, positive

from .qa_admission import AdmissionContext, AdmissionRefused
from .resource_audit import evaluate_budget

DEFAULT_MAX_WORKERS = 57  # owner decision W325: 90 % of the 64 cores of the licensed host
ANALYSES = ("statics", "dynamics")
# 1-128 characters; no trailing '.', which Windows strips from a path, so "LC1."
# and "LC1" would share work/LC1 and the second run would delete the first (R4.1).
CASE_ID = re.compile(r"^[A-Za-z0-9](?:[A-Za-z0-9._-]{0,126}[A-Za-z0-9_-])?$")
RETRYABLE = {"licence_fault", "infra_fault"}
MAX_POOL_RESTARTS = 3  # a worker pool that breaks more often than this ends the batch cleanly
_make_pool = ProcessPoolExecutor  # executor factory; tests inject a thread pool

# --------------------------------------------------------------------------- policy


class CaseFailed(RuntimeError):
    """Raised by an adapter for a definite, non-retryable case failure with its own status (for example a
    non-physical static state). The runner records ``status`` and never retries it."""

    def __init__(self, status: str, message: str):
        super().__init__(message)
        self.status = status


def fault_class(phase: str, *, licensing: bool, io_error: bool) -> tuple[str, bool]:
    """(status, retry) for a failure in ``phase``. Only infrastructure faults are retried (W306)."""
    if licensing:
        return "licence_fault", True
    if io_error or phase == "reopen":
        return "infra_fault", True
    return {
        "admission": "admission_failed",
        "build": "build_failed",
        "load": "load_failed",
        "prepare": "build_failed",
        "statics": "statics_diverged",
        "dynamics": "dynamics_failed",
        "save": "infra_fault",
        "verify": "verify_failed",
        "extract": "extraction_failed",
    }.get(phase, "failed"), False


class BatchGuard:
    """Batch stop rules: solver version drift, two consecutive licence faults, > 5 % of the batch failed."""

    def __init__(self, batch_size: int, fail_fraction: float = 0.05):
        self.limit = max(0, math.floor(fail_fraction * batch_size))
        self.failed = 0
        self.licence_run = 0
        self.stop_reason: str | None = None

    def record(self, attempt: dict, *, final: bool) -> None:
        s = attempt["status"]
        if s == "version_drift":
            self.stop_reason = self.stop_reason or "solver version drift from the pin"
        self.licence_run = self.licence_run + 1 if s == "licence_fault" else 0
        if self.licence_run >= 2:
            self.stop_reason = self.stop_reason or "two consecutive licence faults"
        if final and s != "ok":
            self.failed += 1
            if self.failed > self.limit:
                self.stop_reason = self.stop_reason or f"more than 5 % of the batch failed ({self.failed} cases)"


def resolve_workers(max_workers: int | None, n_cases: int, *, threads: int = 1) -> int:
    """Fit the default pool to the native budget and refuse excess demand."""
    if type(n_cases) is not int or n_cases < 0:
        raise ValueError(f"n_cases must be a whole number >= 0, got {n_cases!r}")
    if type(threads) is not int or threads < 1:
        raise ValueError("threads must be a positive integer")
    ceiling = os.cpu_count() or 1
    if max_workers is None:
        max_workers = min(DEFAULT_MAX_WORKERS, max(1, ceiling // threads))
    if type(max_workers) is not int or max_workers < 1:
        raise ValueError("max_workers must be a positive integer")
    workers = check_workers(min(max_workers, max(1, n_cases)))
    if evaluate_budget(workers, threads, ceiling)["status"] != "WITHIN_BUDGET":
        raise ValueError(f"{workers} workers x {threads} threads exceed {ceiling} host CPUs")
    return workers


def check_workers(n: int) -> int:
    ceiling = os.cpu_count() or 1
    if type(n) is not int or not 1 <= n <= ceiling:
        raise ValueError(f"max_workers must be 1..{ceiling} (cores on this host), got {n}")
    return n


def _check_threads(model, record: dict, phase: str) -> None:
    """Check OrcFxAPI.Model.threadCount before each native operation."""
    actual = model.threadCount
    record.setdefault("observed_threads", {})[phase] = actual
    if type(actual) is not int or actual != record["threads"]:
        raise CaseFailed("thread_mismatch", f"{phase}: requested {record['threads']} threads, got {actual}")


def check_cases(cases: Iterable[dict], *, qa: AdmissionContext | None = None,
                expected_dll: str = "11.6c") -> tuple[list[dict], dict[str, dict[str, str]]]:
    """Check case syntax and require B1–B9 evidence before batch admission.

    Evidence authorities are supplied through ``qa``; submitted case fields
    cannot declare their own approval. Return cases and their validated worker
    bindings. See qa_admission for the contract.
    """
    cases = list(cases)
    seen = set()
    for c in cases:
        cid = c.get("case_id", "")
        if not isinstance(cid, str) or not CASE_ID.fullmatch(cid):
            raise ValueError(f"case_id {cid!r}: letters, digits, '.', '_' and '-' only, "
                             "not ending in '.'")
        if cid.casefold() in seen:
            raise ValueError(f"duplicate case_id {cid!r}")
        seen.add(cid.casefold())
        if c.get("analysis") not in ANALYSES:
            raise ValueError(f"{cid}: analysis {c.get('analysis')!r} not in {ANALYSES}")
        json.dumps(c, allow_nan=False)  # strict JSON, hashed and sent to a worker
    if cases and not isinstance(qa, AdmissionContext):
        raise AdmissionRefused("B1", "missing QA admission context")
    bindings = {}
    for c in cases:
        binding = qa.validate(c, expected_dll)
        bindings[c["case_id"]] = {
            "admitted_input_sha256": binding.admitted_input_sha256,
            "qa_evidence_sha256": binding.qa_evidence_sha256,
        }
    return cases, bindings


# --------------------------------------------------------------------------- digests


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for chunk in iter(lambda: fh.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


_REFERENCE_KEYS = ("BaseFile", "BaseFileNoTracking", "IncludeFile", "RestartingFrom")
_REFERENCE_LINE = re.compile(
    r"^[ \t]*(?:-[ \t]+)?(['\"]?)(BaseFile|BaseFileNoTracking|IncludeFile|RestartingFrom)\1[ \t]*:[ \t]*(.*?)[ \t]*$")
_REFERENCE_WORD = re.compile(r"(BaseFile|BaseFileNoTracking|IncludeFile|RestartingFrom)", re.IGNORECASE)


class _AnyTagLoader(yaml.SafeLoader):
    """Safe loader used only to compose nodes; an unknown local tag stays on its node."""


_NULL_TAG = "tag:yaml.org,2002:null"
_STR_TAG = "tag:yaml.org,2002:str"


def _yaml_references(node, found: list[tuple[str, object]], seen: set[int] | None = None) -> None:
    """Collect (key, value) for every reference key in every mapping node, at any depth.

    Walks the composed node tree, not the constructed mapping: PyYAML keeps only the last of
    repeated keys when it constructs a dict, so ``{IncludeFile: ../outside.yml, IncludeFile:
    local.yml}`` would hide the first reference (Orcina permits repeated IncludeFile entries).
    A null or empty scalar is collected as None; a text scalar (or a scalar under an unknown
    local tag) as its text; any other scalar, sequence or mapping value as a (tag, value) pair,
    which the caller refuses because it is not a file name.
    """
    seen = set() if seen is None else seen
    if id(node) in seen:
        return
    seen.add(id(node))
    if isinstance(node, yaml.MappingNode):
        keys = {k.casefold() for k in _REFERENCE_KEYS}
        for key, value in node.value:
            if (isinstance(key, yaml.ScalarNode) and isinstance(key.value, str)
                    and key.value.strip().casefold() in keys):
                if isinstance(value, yaml.ScalarNode) and value.tag == _NULL_TAG:
                    found.append((key.value.strip(), None))
                elif isinstance(value, yaml.ScalarNode) and (value.tag == _STR_TAG or value.tag.startswith("!")):
                    found.append((key.value.strip(), value.value))
                else:  # a number, Boolean, sequence or mapping names no file
                    found.append((key.value.strip(), (value.tag, getattr(value, "value", None)
                                                      if isinstance(value, yaml.ScalarNode) else "collection")))
            _yaml_references(key, found, seen)
            _yaml_references(value, found, seen)
    elif isinstance(node, yaml.SequenceNode):
        for item in node.value:
            _yaml_references(item, found, seen)


def _check_reference_target(root: Path, base: Path, path: Path, where: str, key: str, value: str) -> None:
    target = (path.parent / value.replace("\\", "/")).resolve()
    if not target.is_relative_to(base):
        raise ValueError(f"{where}: {key} {value!r} resolves outside the model folder; "
                         "the referenced input would not enter the input digest")
    if not target.is_file():
        raise ValueError(f"{where}: {key} {value!r} names no file in the model folder")


def _check_reference_closure(root: Path, files: list[Path]) -> None:
    """Refuse file references that leave ``root`` or name no file below it.

    Two passes per YAML file. A textual pass reads block-style ``Key: value`` lines, so it also
    covers YAML that a safe loader would refuse. A parsed pass reads every document and every
    mapping key at any depth (block, flow ``{BaseFile: x}``, quoted or escaped keys). A file the
    loader cannot parse may not mention a reference key outside a block-style line, because that
    reference could neither be resolved nor hashed. Quoted values are unquoted; empty values and
    comments are ignored; a reference whose value is not text is refused.
    """
    base = root.resolve()
    for path in files:
        if path.suffix.lower() not in (".yml", ".yaml"):
            continue
        text = path.read_text(encoding="utf-8-sig", errors="replace")
        rel = path.relative_to(root).as_posix()
        unmatched: list[int] = []
        for number, line in enumerate(text.splitlines(), 1):
            match = _REFERENCE_LINE.match(line)
            if not match:
                if not line.lstrip().startswith("#") and _REFERENCE_WORD.search(line):
                    unmatched.append(number)
                continue
            _, key, value = match.groups()
            value = value.split(" #", 1)[0].strip()
            if len(value) >= 2 and value[0] == value[-1] and value[0] in "'\"":
                value = value[1:-1]
            if not value or value.startswith("#"):
                continue
            _check_reference_target(root, base, path, f"{rel}:{number}", key, value)
        try:
            documents = list(yaml.compose_all(text, Loader=_AnyTagLoader))  # noqa: S506 - safe loader subclass
        except yaml.YAMLError as exc:
            if unmatched:
                raise ValueError(f"{rel}:{unmatched[0]}: a file reference outside a block-style line in YAML "
                                 "that cannot be parsed; it could not be resolved in the model folder") from exc
            continue
        found: list[tuple[str, object]] = []
        for document in documents:
            _yaml_references(document, found)
        for key, value in found:
            if value is None or (isinstance(value, str) and not value.strip()):
                continue
            if not isinstance(value, str):
                raise ValueError(f"{rel}: {key} {value!r} is not a file name; "
                                 "the referenced input could not enter the input digest")
            _check_reference_target(root, base, path, rel, key, value.strip())


def case_digest(case: dict) -> str:
    """SHA-256 of the canonical case JSON (sorted keys, compact, NaN refused).

    The ledger keeps it so a re-extraction can prove it was given the parameters the
    ``.sim`` was solved with; ``input_digest`` alone cannot be recomputed without the
    built model folder.
    """
    return hashlib.sha256(json.dumps(case, sort_keys=True, separators=(",", ":"),
                                     allow_nan=False).encode()).hexdigest()


def input_digest(master: Path, case: dict) -> str:
    """SHA-256 over the selected relative master path, all model files and case JSON.

    The first line is compact JSON identifying the master relative to its folder.
    Every file below that folder follows, sorted by relative path, regardless of
    type (YAML, CSV, external-function or hydrodynamic data). The canonical case
    JSON is appended last. Absolute preparation and worker paths do not participate.

    A ``BaseFile``, ``BaseFileNoTracking``, ``IncludeFile`` or ``RestartingFrom`` reference in any YAML file
    must resolve to a file inside that folder; otherwise the referenced input would
    load without entering the digest, so ``ValueError`` is raised (#2519).
    """
    master = Path(master)
    root = master.parent
    files = sorted((q for q in root.rglob("*") if q.is_file()),
                   key=lambda q: q.relative_to(root).as_posix())
    _check_reference_closure(root, files)
    h = hashlib.sha256()
    h.update(json.dumps({"master": master.relative_to(root).as_posix()},
                        separators=(",", ":")).encode() + b"\n")
    for p in files:
        h.update(f"{p.relative_to(root).as_posix()}:{sha256_file(p)}\n".encode())
    h.update(json.dumps(case, sort_keys=True, separators=(",", ":")).encode())
    return h.hexdigest()


# --------------------------------------------------------------------------- worker

_WORKER: dict[str, Any] = {}


def _utc() -> str:
    return dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def _adapter(path: str):
    mod, _, attr = path.partition(":")
    obj = importlib.import_module(mod)
    for part in attr.split("."):
        obj = getattr(obj, part)
    return obj


def _api(pin: str, expected_dll: str):
    from digitalmodel.solvers.orcaflex import orcaflex_api

    if not _WORKER.get("configured"):
        if not orcaflex_api.is_configured():
            orcaflex_api.configure(pin)
        _WORKER["configured"] = True  # an already-configured process keeps its pin; the DLL check below decides
    ofx = orcaflex_api.api()
    return ofx, ofx.DLLVersion()


def _text(exc: BaseException) -> str:
    """``str(exc)``, or a placeholder when that raises, so a consumed attempt keeps its record (#2128)."""
    try:
        return str(exc)
    except Exception:  # noqa: BLE001 - the record must still be written
        return "<unprintable exception>"


def _describe(exc: BaseException, limit: int = 2000) -> str:
    """``Type: text`` for a ledger record, cut to ``limit`` characters."""
    return f"{type(exc).__name__}: {_text(exc)}"[:limit]


def _is_licensing(ofx, exc: BaseException) -> bool:
    status = getattr(exc, "status", None)
    code = getattr(ofx, "stLicensingError", object())
    return status == code or "licen" in _text(exc).lower()


def _is_io(ofx, exc: BaseException) -> bool:
    status = getattr(exc, "status", None)
    return isinstance(exc, OSError) or status in (getattr(ofx, "stFileReadError", object()),
                                                  getattr(ofx, "stFileWriteError", object()))


def _verify(ofx, model, analysis: str) -> None:
    state = model.state
    if analysis == "statics":
        if state != ofx.ModelState.InStaticState:
            raise RuntimeError(f"reopened result is in state {state!r}, expected the static state")
        return
    if state != ofx.ModelState.SimulationStopped:
        raise RuntimeError(f"reopened result is in state {state!r}, expected a completed simulation")
    ts = model.simulationTimeStatus
    if not (math.isfinite(ts.CurrentTime) and math.isfinite(ts.StopTime)):
        raise RuntimeError("simulation current and stop times must be finite")
    if ts.CurrentTime < ts.StopTime - 1e-6:
        raise RuntimeError(f"simulation ended at {ts.CurrentTime} s before its stop time {ts.StopTime} s")


def run_one(case: dict, *, adapter: str, out_dir: str, attempt: int = 1, pin: str = "11.6",
            expected_dll: str = "11.6c", threads: int = 1, keep_sim: bool = False,
            admitted_input_sha256: str | None = None, qa_evidence_sha256: str | None = None) -> dict:
    """Execute a case admitted by run_cases; failures become ledger records.

    This worker primitive consumes the parent admission identities. It does
    not authenticate signatures independently and is not an admission API.
    """
    out = Path(out_dir)
    cid = case["case_id"]
    work = out / "work" / cid
    rec: dict[str, Any] = {"case_id": cid, "attempt": attempt, "analysis": case["analysis"],
                           "started_utc": _utc(), "worker_pid": os.getpid(), "threads": threads,
                           "input_sha256": None, "orcaflex_dll": None, "sim_sha256": None, "sim_bytes": None,
                           "sim_kept": None, "results_path": None, "results_sha256": None, "message": ""}
    rec["qa_evidence_sha256"] = qa_evidence_sha256
    rec["pin"] = pin
    timings: dict[str, float] = {}
    t_all, cpu0 = time.perf_counter(), time.process_time()
    phase = "admission"
    ofx = None
    built = False
    try:
        if not admitted_input_sha256 or not qa_evidence_sha256:
            raise AdmissionRefused("B1", "worker is missing parent admission identities")
        resolve_workers(1, 1, threads=threads)
        phase = "load"
        ad = _adapter(adapter)
        if work.exists():
            shutil.rmtree(work)
        phase = "build"
        built = True
        t = time.perf_counter()
        master = Path(ad.build(case, work / "model"))
        rec["input_sha256"] = input_digest(master, case)
        rec["case_sha256"] = case_digest(case)
        timings["build"] = time.perf_counter() - t

        phase = "admission"
        if rec["input_sha256"] != admitted_input_sha256:
            raise AdmissionRefused("B2", "built input differs from admitted fingerprint")

        phase = "load"
        ofx, dll = _api(pin, expected_dll)
        rec["orcaflex_dll"] = dll
        if dll != expected_dll:
            rec.update(status="version_drift", retry=False, message=f"DLL {dll} != pinned {expected_dll}")
            return rec
        t = time.perf_counter()
        model = ofx.Model(str(master), threadCount=threads)
        _check_threads(model, rec, "load")
        timings["load"] = time.perf_counter() - t
        phase = "prepare"
        if hasattr(ad, "prepare"):
            ad.prepare(model, case)

        phase = "statics"
        t = time.perf_counter()
        _check_threads(model, rec, "statics")
        info = ad.statics(model, case) if hasattr(ad, "statics") else None
        if not hasattr(ad, "statics"):
            model.CalculateStatics()
        timings["statics"] = time.perf_counter() - t

        if case["analysis"] == "dynamics":
            phase = "dynamics"
            t = time.perf_counter()
            _check_threads(model, rec, "dynamics")
            model.RunSimulation()
            timings["dynamics"] = time.perf_counter() - t
            if model.state == ofx.ModelState.SimulationStoppedUnstable:
                raise RuntimeError("simulation stopped unstable")
            ts = model.simulationTimeStatus
            simulated = positive("simulated duration (s)", finite("simulation CurrentTime (s)", ts.CurrentTime)
                                 - finite("simulation StartTime (s)", ts.StartTime))
            rec["simulated_s"] = simulated
            rec["wall_s_per_simulated_s"] = timings["dynamics"] / simulated

        phase = "save"
        t = time.perf_counter()
        sim = work / f"{cid}.sim"
        model.SaveSimulation(str(sim))
        del model
        timings["save"] = time.perf_counter() - t
        rec["sim_sha256"], rec["sim_bytes"] = sha256_file(sim), sim.stat().st_size

        phase = "reopen"
        t = time.perf_counter()
        reopened = ofx.Model(str(sim), threadCount=threads)
        _check_threads(reopened, rec, "reopen")
        timings["reopen"] = time.perf_counter() - t
        phase = "verify"
        _verify(ofx, reopened, case["analysis"])

        phase = "extract"
        t = time.perf_counter()
        channels = ad.extract(reopened, case)
        timings["extract"] = time.perf_counter() - t
        res = out / "results" / f"{cid}.json"
        res.parent.mkdir(parents=True, exist_ok=True)
        res.write_text(json.dumps({"case_id": cid, "input_sha256": rec["input_sha256"], "sim_sha256": rec["sim_sha256"],
                                   "qa_evidence_sha256": rec["qa_evidence_sha256"],
                                   "statics_info": info, "channels": channels}, indent=1, sort_keys=True, allow_nan=False),
                       encoding="utf-8")
        rec["results_path"] = res.relative_to(out).as_posix()
        rec["results_sha256"] = sha256_file(res)
        del reopened
        if keep_sim:
            rec["sim_kept"] = sim.relative_to(out).as_posix()
        else:
            sim.unlink()
        rec.update(status="ok", retry=False)
    except Exception as exc:  # noqa: BLE001 - every failure becomes a ledger record
        if isinstance(exc, CaseFailed):
            status, retry = exc.status, False
        else:
            lic = ofx is not None and _is_licensing(ofx, exc)
            io = _is_io(ofx, exc)
            status, retry = fault_class(phase, licensing=lic, io_error=io)
        rec.update(status=status, retry=retry, phase=phase, message=_describe(exc))
    finally:
        timings["total"] = time.perf_counter() - t_all
        rec["timings_s"] = {k: round(v, 3) for k, v in timings.items()}
        rec["cpu_s"] = round(time.process_time() - cpu0, 3)
        rec["finished_utc"] = _utc()
        if built and rec.get("status") != "ok":
            _keep_failed_evidence(out, work, cid, attempt, rec)
        elif built and not keep_sim:
            shutil.rmtree(work / "model", ignore_errors=True)
    return rec


def _keep_failed_evidence(out: Path, work: Path, cid: str, attempt: int, rec: dict) -> None:
    """Move a failed attempt's built inputs and partial ``.sim`` to ``failed/<case>/attempt-<n>`` (#2124).

    The next attempt rebuilds ``work/<case>``, so evidence left there would be erased. An existing
    folder for the same attempt is not overwritten (``attempt-<n>.1``, ``.2`` ...). If a folder check or
    the move fails with any error, the evidence stays in ``work/<case>`` and the error is recorded; nothing
    is deleted and nothing raises, so the consumed attempt keeps its record (#2128).
    """
    try:
        if not work.exists():
            return
        base = out / "failed" / cid
        dest = base / f"attempt-{attempt}"
        n = 0
        while dest.exists():
            n += 1
            dest = base / f"attempt-{attempt}.{n}"
        base.mkdir(parents=True, exist_ok=True)
        shutil.move(str(work), str(dest))
    except Exception as exc:  # noqa: BLE001 - keep the record; the evidence stays where it was
        rec["failed_evidence"] = work.relative_to(out).as_posix()
        rec["retry"] = False  # a retry would remove the only copy in work
        rec["failed_evidence_error"] = _describe(exc, 500)
        return
    rec["failed_evidence"] = dest.relative_to(out).as_posix()


def reextract(case: dict, *, adapter: str, out_dir: str | Path, ledger_record: dict, pin: str = "11.6",
              expected_dll: str = "11.6c", tag: str = "reextract") -> dict:
    """Extract a kept ``.sim`` again with the adapter's current ``extract`` (no re-solve).

    The case must carry the ledger's ``case_id``, ``analysis`` and ``case_sha256`` (the canonical case JSON the
    ``.sim`` was solved with; a record without it is refused), the ``.sim`` must still carry the digest of
    ``ledger_record`` and the DLL must equal the recorded one. The new
    results go to ``reextractions/<case>/<tag>.json`` and a successful ledger record (``event`` = ``tag``, with the original
    input digest and solver version) is appended, so the latest ok record points at the new results. If that
    append fails, the record is returned with ``ledger_error`` instead of raising."""
    out = Path(out_dir)
    cid = case["case_id"]
    rec = {k: ledger_record.get(k) for k in ("case_id", "attempt", "analysis", "input_sha256", "orcaflex_dll",
                                              "sim_sha256", "sim_bytes", "sim_kept", "threads",
                                              "qa_evidence_sha256", "case_sha256")}
    rec.update(event=tag, started_utc=_utc(), results_path=None, results_sha256=None, message="")
    t0 = time.perf_counter()
    try:
        if cid != rec["case_id"] or case["analysis"] != rec["analysis"]:
            raise ValueError("case_id or analysis differs from the ledger record")
        if not rec["case_sha256"] or case_digest(case) != rec["case_sha256"]:
            raise ValueError("case parameters differ from the ledger record (case_sha256)")
        if not CASE_ID.fullmatch(tag):
            raise ValueError("invalid re-extraction tag")
        sim = out / ledger_record["sim_kept"]
        if sha256_file(sim) != ledger_record["sim_sha256"]:
            raise RuntimeError("sim digest differs from the ledger record")
        ofx, dll = _api(pin, expected_dll)
        if dll != ledger_record["orcaflex_dll"]:
            raise RuntimeError(f"DLL {dll} != recorded {ledger_record['orcaflex_dll']}")
        resolve_workers(1, 1, threads=rec["threads"])
        model = ofx.Model(str(sim), threadCount=rec["threads"])
        _check_threads(model, rec, "reextract")
        _verify(ofx, model, case["analysis"])
        channels = _adapter(adapter).extract(model, case)
        del model
        res = out / "reextractions" / cid / f"{tag}.json"
        res.parent.mkdir(parents=True, exist_ok=True)
        prev = json.loads((out / ledger_record["results_path"]).read_text(encoding="utf-8")) \
            if ledger_record.get("results_path") and (out / ledger_record["results_path"]).exists() else {}
        res.write_text(json.dumps({"case_id": cid, "input_sha256": rec["input_sha256"], "sim_sha256": rec["sim_sha256"],
                                   "qa_evidence_sha256": rec["qa_evidence_sha256"],
                                   "statics_info": prev.get("statics_info"), "channels": channels},
                                  indent=1, sort_keys=True, allow_nan=False), encoding="utf-8")
        rec.update(status="ok", results_path=res.relative_to(out).as_posix(), results_sha256=sha256_file(res))
    except Exception as exc:  # noqa: BLE001 - recorded, never raised
        rec.update(status="extraction_failed", message=f"{type(exc).__name__}: {exc}"[:2000])
    rec["timings_s"] = {"reextract": round(time.perf_counter() - t0, 3)}
    rec["finished_utc"] = _utc()
    try:
        with (out / "ledger.jsonl").open("a", encoding="utf-8") as fh:
            fh.write(json.dumps(rec, sort_keys=True) + "\n")
    except Exception as exc:  # noqa: BLE001 - the outcome is returned even without its ledger line
        rec["ledger_error"] = f"{type(exc).__name__}: {exc}"[:2000]
    return rec


# --------------------------------------------------------------------------- parent


def campaign_cases(records: Iterable[dict]) -> list[dict]:
    """Map native ok/not_run/other statuses to completed/unrun/failed campaign rows.

    Native failure statuses identify failure classes; input records remain unchanged.
    """
    rows = []
    for record in records:
        native = record["status"]
        status = "completed" if native == "ok" else "unrun" if native == "not_run" else "failed"
        row = {"id": record["case_id"], "status": status}
        if status == "failed":
            row["failure_class"] = record.get("failure_class") or native
        rows.append(row)
    return rows


def write_stop_record(path: Path | None, reason: str | None, records: Iterable[dict]) -> None:
    """Write the opt-in campaign disposition beside batch outputs at the caller's path."""
    if path is None:
        return
    from digitalmodel.workflows.campaign_state import classify_stop

    record = classify_stop(reason, campaign_cases(records))
    payload = {"disposition": record.disposition.value, "reason": record.reason,
               "failed_ids": record.failed_ids, "untouched_ids": record.untouched_ids,
               "clears_when": record.clears_when, "auto_resume_allowed": record.auto_resume_allowed}
    Path(path).write_text(json.dumps(payload, indent=2, sort_keys=True), encoding="utf-8")


def run_cases(cases: Iterable[dict], *, adapter: str, out_dir: Path | str, max_workers: int | None = None,
              max_attempts: int = 3, keep_sim: bool = False, pin: str = "11.6", expected_dll: str = "11.6c",
              threads: int = 1, on_record=None, stop_record_path: Path | None = None,
              qa: AdmissionContext | None = None) -> dict:
    """Run ``cases`` on ``max_workers`` processes; returns the final record per case and the stop reason.

    At most ``max_workers`` cases are in flight: a case is submitted only when a worker slot is free, so a stop
    rule that trips leaves every case not yet submitted as ``not_run`` (running cases finish and are recorded).
    A retry joins the back of the queue. If the worker pool breaks (a worker process died), its in-flight cases
    are recorded as ``infra_fault`` attempts (retried within ``max_attempts``), nothing more is submitted to it,
    and a new pool is started once they are drained; after ``MAX_POOL_RESTARTS`` restarts the batch stops.
    A ledger append or ``on_record`` failure is kept on the record (``ledger_error`` / ``callback_error``),
    ends retries for that case and stops the batch; a stop-record write failure is returned as
    ``stop_record_error``. None of these raise, so finished outcomes are never lost."""
    if type(max_attempts) is not int or max_attempts < 1:
        raise ValueError("max_attempts must be a positive integer")
    cases, bindings = check_cases(cases, qa=qa, expected_dll=expected_dll)
    workers = resolve_workers(max_workers, len(cases), threads=threads)
    out = Path(out_dir)
    out.mkdir(parents=True, exist_ok=True)
    ledger = out / "ledger.jsonl"
    guard = BatchGuard(len(cases))
    final: dict[str, dict] = {}
    kw = dict(adapter=adapter, out_dir=str(out), pin=pin, expected_dll=expected_dll, threads=threads,
              keep_sim=keep_sim)
    t0 = time.perf_counter()
    queue: deque[tuple[dict, int]] = deque((c, 1) for c in cases)
    pending: dict[Future, tuple[dict, int]] = {}
    restarts = 0
    broken = False
    pool = _make_pool(max_workers=workers)
    try:
        while queue or pending:
            if guard.stop_reason:
                while queue:
                    c, a = queue.popleft()
                    final[c["case_id"]] = {"case_id": c["case_id"], "attempt": a - 1, "status": "not_run",
                                           "message": f"batch stopped: {guard.stop_reason}"}
            elif broken and not pending:
                pool.shutdown(wait=False, cancel_futures=True)
                restarts += 1
                if restarts > MAX_POOL_RESTARTS:
                    guard.stop_reason = f"worker pool broken {restarts} times"
                    continue
                pool, broken = _make_pool(max_workers=workers), False
            while queue and not broken and guard.stop_reason is None and len(pending) < workers:
                c, a = queue.popleft()
                try:
                    pending[pool.submit(run_one, c, attempt=a, **kw, **bindings[c["case_id"]])] = (c, a)
                except BrokenProcessPool:
                    queue.appendleft((c, a))
                    broken = True
            if not pending:
                continue
            done, _ = wait(pending, return_when=FIRST_COMPLETED)
            for fut in done:
                case, attempt = pending.pop(fut)
                if fut.cancelled():
                    continue
                try:
                    rec = fut.result()
                except Exception as exc:  # a worker process died
                    broken = broken or isinstance(exc, BrokenProcessPool)
                    rec = {"case_id": case["case_id"], "attempt": attempt, "status": "infra_fault", "retry": True,
                           "message": f"worker lost: {type(exc).__name__}: {exc}", "finished_utc": _utc()}
                again = rec.get("retry") and attempt < max_attempts and guard.stop_reason is None
                try:
                    with ledger.open("a", encoding="utf-8") as fh:
                        fh.write(json.dumps(rec, sort_keys=True) + "\n")
                except Exception as exc:  # noqa: BLE001 - keep the outcome; no retry without its ledger line
                    rec["ledger_error"] = f"{type(exc).__name__}: {exc}"[:2000]
                    again = False
                    guard.stop_reason = guard.stop_reason or f"ledger append failed: {rec['ledger_error']}"
                guard.record(rec, final=not again)
                if on_record is not None:
                    try:
                        on_record(rec)
                    except Exception as exc:  # noqa: BLE001 - the ledger line exists; stop the batch
                        rec["callback_error"] = f"{type(exc).__name__}: {exc}"[:2000]
                        again = False
                        guard.stop_reason = guard.stop_reason or f"on_record callback failed: {rec['callback_error']}"
                if again and guard.stop_reason is None:
                    queue.append((case, attempt + 1))
                else:
                    final[case["case_id"]] = rec
    finally:
        pool.shutdown(wait=not broken, cancel_futures=True)
    results = [final[c["case_id"]] for c in cases if c["case_id"] in final]
    stop_error = None
    try:
        write_stop_record(stop_record_path, guard.stop_reason, results)
    except Exception as exc:  # noqa: BLE001 - the results are returned even without the stop record
        stop_error = f"{type(exc).__name__}: {exc}"[:2000]
    return {"results": results, "stop_reason": guard.stop_reason, "workers": workers,
            "wall_s": round(time.perf_counter() - t0, 3), "stop_record_error": stop_error}
