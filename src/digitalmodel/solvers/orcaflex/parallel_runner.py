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
5. records timings per step, CPU time, the OrcaFlex DLL version and the digests, the load route
   with every warning message raised while loading, and for dynamics the wall time per simulated
   second (``dynamics_evidence``).

The ``.sim`` file is kept locally (referenced by its digest) or deleted after verification.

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
import warnings
from collections import deque
from concurrent.futures import FIRST_COMPLETED, Future, ProcessPoolExecutor, wait
from concurrent.futures.process import BrokenProcessPool
from pathlib import Path
from typing import Any, Iterable

from .qa_admission import AdmissionContext, AdmissionRefused
from .resource_audit import evaluate_budget

DEFAULT_MAX_WORKERS = 57  # owner decision W325: 90 % of the 64 cores of the licensed host
ANALYSES = ("statics", "dynamics")
CASE_ID = re.compile(r"^[A-Za-z0-9][A-Za-z0-9._-]{0,127}$")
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
            raise ValueError(f"case_id {cid!r}: letters, digits, '.', '_' and '-' only")
        if cid in seen:
            raise ValueError(f"duplicate case_id {cid!r}")
        seen.add(cid)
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


_REFERENCE_LINE = re.compile(
    r"^[ \t]*(?:-[ \t]+)?(BaseFile|IncludeFile|RestartingFrom)[ \t]*:[ \t]*(.*?)[ \t]*$")


def _check_reference_closure(root: Path, files: list[Path]) -> None:
    """Refuse file references that leave ``root`` or name no file below it.

    The scan is textual so it also covers YAML that a safe loader would refuse.
    Quoted values are unquoted; empty values and comments are ignored.
    """
    base = root.resolve()
    for path in files:
        if path.suffix.lower() not in (".yml", ".yaml"):
            continue
        text = path.read_text(encoding="utf-8-sig", errors="replace")
        for number, line in enumerate(text.splitlines(), 1):
            match = _REFERENCE_LINE.match(line)
            if not match:
                continue
            key, value = match.groups()
            value = value.split(" #", 1)[0].strip()
            if len(value) >= 2 and value[0] == value[-1] and value[0] in "'\"":
                value = value[1:-1]
            if not value or value.startswith("#"):
                continue
            target = (path.parent / value.replace("\\", "/")).resolve()
            where = f"{path.relative_to(root).as_posix()}:{number}"
            if not target.is_relative_to(base):
                raise ValueError(f"{where}: {key} {value!r} resolves outside the model folder; "
                                 "the referenced input would not enter the input digest")
            if not target.is_file():
                raise ValueError(f"{where}: {key} {value!r} names no file in the model folder")


def input_digest(master: Path, case: dict) -> str:
    """SHA-256 over the selected relative master path, all model files and case JSON.

    The first line is compact JSON identifying the master relative to its folder.
    Every file below that folder follows, sorted by relative path, regardless of
    type (YAML, CSV, external-function or hydrodynamic data). The canonical case
    JSON is appended last. Absolute preparation and worker paths do not participate.

    A ``BaseFile``, ``IncludeFile`` or ``RestartingFrom`` reference in any YAML file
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


def _is_licensing(ofx, exc: BaseException) -> bool:
    status = getattr(exc, "status", None)
    code = getattr(ofx, "stLicensingError", object())
    return status == code or "licen" in str(exc).lower()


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
    # SimulationStopped also covers a paused simulation saved and reopened
    # (Orcina, C_GetSimulationComplete), so the completion flag is required too.
    complete = getattr(model, "simulationComplete", None)
    if complete is not True:
        raise RuntimeError(f"reopened result reports simulationComplete {complete!r}; True is required")
    ts = model.simulationTimeStatus
    times = {name: getattr(ts, name, None) for name in ("CurrentTime", "StopTime")}
    for name, value in times.items():
        if not isinstance(value, (int, float)) or isinstance(value, bool) or not math.isfinite(value):
            raise RuntimeError(f"reopened result reports {name} {value!r} s; a finite time is required")
    if ts.CurrentTime < ts.StopTime - 1e-6:
        raise RuntimeError(f"simulation ended at {ts.CurrentTime} s before its stop time {ts.StopTime} s")


LOAD_ROUTE = "OrcFxAPI.Model(<master path>)"  # the only load route run_one uses


def _finite_or_none(value) -> float | None:
    """A JSON-safe time: a finite float, else None (RFC 8259 has no NaN or Infinity)."""
    try:
        number = float(value)
    except (TypeError, ValueError):
        return None
    return number if math.isfinite(number) else None


def dynamics_rate(model, wall_s: float) -> dict:
    """Wall-clock seconds per simulated second for a completed simulation (#2520).

    ``run_one`` calls this only after ``_verify`` has confirmed on the reopened
    result that ``simulationComplete`` is True and the simulation reached its
    stop time. A run that has a dynamics timing and then fails dynamics, save,
    reopen or verify gets ``dynamics_unverified`` instead (wall time and
    reason, no rate). A run that fails load, prepare or statics has no
    dynamics timing and keeps ``dynamics_evidence`` None. An extraction
    failure after verification keeps the rate.

    Simulated duration = ``StopTime - StartTime`` of ``model.simulationTimeStatus``
    (OrcaFlex time starts at the negative build-up start, so the build-up
    stage is included). Example: 120 s wall for -10 s to 590 s is
    120 / 600 = 0.2 s/s. A missing, non-finite or non-positive duration gives
    ``None`` with the reason; no duration is assumed.
    """
    ts = getattr(model, "simulationTimeStatus", None)
    start = _finite_or_none(getattr(ts, "StartTime", None))
    stop = _finite_or_none(getattr(ts, "StopTime", None))
    rec = {"wall_s": round(wall_s, 3), "simulated_start_s": start, "simulated_stop_s": stop,
           "simulated_duration_s": None, "wall_s_per_simulated_s": None, "reason": None}
    if start is None or stop is None:
        rec["reason"] = ("simulation start or stop time not reported as a finite number: "
                         f"start {getattr(ts, 'StartTime', None)!r}, stop {getattr(ts, 'StopTime', None)!r}")
        return rec
    duration = stop - start
    if not math.isfinite(duration) or duration <= 0:
        rec["reason"] = f"simulated duration {duration!r} s is not positive and finite"
        return rec
    rec["simulated_duration_s"] = duration
    rec["wall_s_per_simulated_s"] = wall_s / duration
    return rec


def dynamics_unverified(wall_s: float, reason: str) -> dict:
    """Dynamics wall time of a run not verified complete: no simulated duration, no rate."""
    return {"wall_s": round(wall_s, 3), "simulated_start_s": None, "simulated_stop_s": None,
            "simulated_duration_s": None, "wall_s_per_simulated_s": None,
            "reason": f"no rate: the simulation was not verified complete ({reason})"}


def model_warnings(model) -> tuple[list[str], str | None]:
    """OrcaFlex's own load messages from ``Model.warnings`` (Orcina Python reference, Model).

    Python ``warnings`` do not carry these. Returns (messages, reason when unreadable).
    """
    try:
        raw = model.warnings
        items = [raw] if isinstance(raw, str) else list(raw or ())
    except Exception as exc:  # noqa: BLE001 - evidence, not control flow
        return [], f"Model.warnings not readable: {type(exc).__name__}: {exc}"
    return [f"OrcaFlex: {item}" for item in items], None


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
                           "sim_kept": None, "results_path": None, "results_sha256": None, "message": "",
                           "load_evidence": None, "dynamics_evidence": None}
    rec["qa_evidence_sha256"] = qa_evidence_sha256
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
        # Route, pin and DLL are recorded before construction; Python warnings are
        # kept even when construction raises; OrcaFlex's own messages are read
        # from Model.warnings straight after a successful load.
        load_ev: dict[str, Any] = {"route": LOAD_ROUTE, "pin": pin, "orcaflex_dll": dll,
                                   "messages": [], "model_warnings_reason": None}
        rec["load_evidence"] = load_ev
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            try:
                model = ofx.Model(str(master), threadCount=threads)
            finally:
                load_ev["messages"] = [f"{w.category.__name__}: {w.message}" for w in caught]
        timings["load"] = time.perf_counter() - t
        from_model, load_ev["model_warnings_reason"] = model_warnings(model)
        load_ev["messages"] += from_model
        _check_threads(model, rec, "load")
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
            try:
                model.RunSimulation()
            finally:
                timings["dynamics"] = time.perf_counter() - t
            if model.state == ofx.ModelState.SimulationStoppedUnstable:
                raise RuntimeError("simulation stopped unstable")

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
        if "dynamics" in timings:  # the rate is published only for a verified complete run
            rec["dynamics_evidence"] = dynamics_rate(reopened, timings["dynamics"])

        phase = "extract"
        t = time.perf_counter()
        channels = ad.extract(reopened, case)
        timings["extract"] = time.perf_counter() - t
        res = out / "results" / f"{cid}.json"
        res.parent.mkdir(parents=True, exist_ok=True)
        res.write_text(json.dumps({"case_id": cid, "input_sha256": rec["input_sha256"], "sim_sha256": rec["sim_sha256"],
                                   "qa_evidence_sha256": rec["qa_evidence_sha256"],
                                   "statics_info": info, "channels": channels}, indent=1, sort_keys=True),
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
        rec.update(status=status, retry=retry, phase=phase, message=f"{type(exc).__name__}: {exc}"[:2000])
        if "dynamics" in timings and rec["dynamics_evidence"] is None:
            rec["dynamics_evidence"] = dynamics_unverified(timings["dynamics"], f"{status} in {phase}")
    finally:
        timings["total"] = time.perf_counter() - t_all
        rec["timings_s"] = {k: round(v, 3) for k, v in timings.items()}
        rec["cpu_s"] = round(time.process_time() - cpu0, 3)
        rec["finished_utc"] = _utc()
        if built and (not keep_sim or rec.get("status") != "ok"):
            shutil.rmtree(work / "model", ignore_errors=True)
        if built and not keep_sim and rec.get("status") != "ok":  # a .sim saved before a later phase failed is not kept
            try:
                (work / f"{cid}.sim").unlink(missing_ok=True)
            except OSError:
                pass
    return rec


def reextract(case: dict, *, adapter: str, out_dir: str | Path, ledger_record: dict, pin: str = "11.6",
              expected_dll: str = "11.6c", tag: str = "reextract") -> dict:
    """Extract a kept ``.sim`` again with the adapter's current ``extract`` (no re-solve).

    The ``.sim`` must still carry the digest of ``ledger_record`` and the DLL must equal the recorded one. The new
    results go to ``results/<case>.<tag>.json`` and a successful ledger record (``event`` = ``tag``, with the original
    input digest and solver version) is appended, so the latest ok record points at the new results."""
    out = Path(out_dir)
    cid = case["case_id"]
    rec = {k: ledger_record.get(k) for k in ("case_id", "attempt", "analysis", "input_sha256", "orcaflex_dll",
                                              "sim_sha256", "sim_bytes", "sim_kept", "threads",
                                              "qa_evidence_sha256")}
    rec.update(event=tag, started_utc=_utc(), results_path=None, results_sha256=None, message="")
    t0 = time.perf_counter()
    try:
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
        res = out / "results" / f"{cid}.{tag}.json"
        prev = json.loads((out / ledger_record["results_path"]).read_text(encoding="utf-8")) \
            if ledger_record.get("results_path") and (out / ledger_record["results_path"]).exists() else {}
        res.write_text(json.dumps({"case_id": cid, "input_sha256": rec["input_sha256"], "sim_sha256": rec["sim_sha256"],
                                   "qa_evidence_sha256": rec["qa_evidence_sha256"],
                                   "statics_info": prev.get("statics_info"), "channels": channels},
                                  indent=1, sort_keys=True), encoding="utf-8")
        rec.update(status="ok", results_path=res.relative_to(out).as_posix(), results_sha256=sha256_file(res))
    except Exception as exc:  # noqa: BLE001 - recorded, never raised
        rec.update(status="extraction_failed", message=f"{type(exc).__name__}: {exc}"[:2000])
    rec["timings_s"] = {"reextract": round(time.perf_counter() - t0, 3)}
    rec["finished_utc"] = _utc()
    with (out / "ledger.jsonl").open("a", encoding="utf-8") as fh:
        fh.write(json.dumps(rec, sort_keys=True) + "\n")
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
    and a new pool is started once they are drained; after ``MAX_POOL_RESTARTS`` restarts the batch stops."""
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
                guard.record(rec, final=not again)
                with ledger.open("a", encoding="utf-8") as fh:
                    fh.write(json.dumps(rec, sort_keys=True) + "\n")
                if on_record is not None:
                    on_record(rec)
                if again and guard.stop_reason is None:
                    queue.append((case, attempt + 1))
                else:
                    final[case["case_id"]] = rec
    finally:
        pool.shutdown(wait=not broken, cancel_futures=True)
    results = [final[c["case_id"]] for c in cases if c["case_id"] in final]
    if stop_record_path is not None:
        write_stop_record(stop_record_path, guard.stop_reason, results)
    return {"results": results, "stop_reason": guard.stop_reason, "workers": workers,
            "wall_s": round(time.perf_counter() - t0, 3)}
