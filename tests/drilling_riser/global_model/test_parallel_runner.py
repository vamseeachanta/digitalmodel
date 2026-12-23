"""Native parallel OrcaFlex runner: retry policy, stop rules, ledger, and a solver round trip."""

from __future__ import annotations

import json
import threading
import time as _time
from concurrent.futures import ThreadPoolExecutor
from concurrent.futures.process import BrokenProcessPool
from dataclasses import replace
from pathlib import Path
from types import SimpleNamespace

import pytest

from digitalmodel.solvers.orcaflex import orcaflex_api
from digitalmodel.solvers.orcaflex import parallel_runner as pr
from digitalmodel.solvers.orcaflex.qa_admission import AdmissionContext, AdmissionRefused
from tests.solvers.orcaflex.qa_fixtures import control_fingerprint, make_qa

# --------------------------------------------------------------------------- fault classes (W306)


@pytest.mark.parametrize(
    ("phase", "licensing", "io_error", "expected"),
    [
        ("load", True, False, ("licence_fault", True)),
        ("statics", True, False, ("licence_fault", True)),
        ("save", False, True, ("infra_fault", True)),
        ("reopen", False, False, ("infra_fault", True)),  # a result that will not reopen: truncated file
        ("statics", False, False, ("statics_diverged", False)),
        ("dynamics", False, False, ("dynamics_failed", False)),
        ("extract", False, False, ("extraction_failed", False)),
        ("build", False, False, ("build_failed", False)),
        ("verify", False, False, ("verify_failed", False)),
    ],
)
def test_fault_class_retries_infrastructure_only(phase, licensing, io_error, expected):
    assert pr.fault_class(phase, licensing=licensing, io_error=io_error) == expected


def test_unstable_simulation_is_not_retried():
    assert pr.fault_class("dynamics", licensing=False, io_error=False)[1] is False


def test_case_failed_carries_its_status_and_is_never_retried():
    e = pr.CaseFailed("nonphysical_static", "ring yawed 180 deg")
    assert e.status == "nonphysical_static" and "yawed" in str(e)


# --------------------------------------------------------------------------- batch stop rules


def test_guard_stops_on_version_drift():
    g = pr.BatchGuard(batch_size=100)
    g.record({"status": "version_drift"}, final=True)
    assert "version" in g.stop_reason


def test_guard_stops_on_two_consecutive_licence_faults():
    g = pr.BatchGuard(batch_size=100)
    g.record({"status": "licence_fault"}, final=False)
    assert g.stop_reason is None
    g.record({"status": "ok"}, final=True)
    g.record({"status": "licence_fault"}, final=False)
    assert g.stop_reason is None  # not consecutive
    g.record({"status": "licence_fault"}, final=False)
    assert "licence" in g.stop_reason


def test_guard_stops_when_more_than_5_percent_of_the_batch_fails():
    g = pr.BatchGuard(batch_size=40)  # 5 % of 40 = 2 cases
    for _ in range(2):
        g.record({"status": "statics_diverged"}, final=True)
    assert g.stop_reason is None
    g.record({"status": "statics_diverged"}, final=True)
    assert "5 %" in g.stop_reason


def test_worker_count_is_capped():
    assert pr.DEFAULT_MAX_WORKERS == 57
    with pytest.raises(ValueError):
        pr.check_workers(0)
    with pytest.raises(ValueError):
        pr.check_workers(10_000)


# --------------------------------------------------------------------------- hashing and ledger


def test_input_digest_covers_model_files_and_case(tmp_path: Path):
    (tmp_path / "includes").mkdir()
    (tmp_path / "master.yml").write_text("a: 1\n", encoding="utf-8")
    (tmp_path / "includes" / "x.yml").write_text("b: 2\n", encoding="utf-8")
    case = {"case_id": "C1", "analysis": "statics", "params": {"h": 1}}
    d1 = pr.input_digest(tmp_path / "master.yml", case)
    d2 = pr.input_digest(tmp_path / "master.yml", {**case, "params": {"h": 2}})
    (tmp_path / "includes" / "x.yml").write_text("b: 3\n", encoding="utf-8")
    d3 = pr.input_digest(tmp_path / "master.yml", case)
    assert len({d1, d2, d3}) == 3


def test_input_digest_hashes_references_inside_the_model_folder(tmp_path):
    """#2519: an in-folder IncludeFile is resolved and its edit changes the digest."""
    (tmp_path / "lib").mkdir()
    (tmp_path / "master.yml").write_text(
        "BaseFile: base.yml\nLines:\n  - IncludeFile: 'lib/line.yml'  # comment\n", encoding="utf-8")
    (tmp_path / "base.yml").write_text("General: {}\n", encoding="utf-8")
    (tmp_path / "lib" / "line.yml").write_text("Length: 10\n", encoding="utf-8")
    case = {"case_id": "C1", "analysis": "statics"}
    before = pr.input_digest(tmp_path / "master.yml", case)
    (tmp_path / "lib" / "line.yml").write_text("Length: 11\n", encoding="utf-8")
    assert pr.input_digest(tmp_path / "master.yml", case) != before


@pytest.mark.parametrize("reference", (
    "BaseFile: ../outside.yml",
    "- IncludeFile: ../outside.yml",
    "RestartingFrom: \"../outside.yml\"",
    "IncludeFile: missing.yml",
))
def test_input_digest_refuses_references_it_cannot_hash(tmp_path, reference):
    """#2519: a reference outside the folder (or to no file) would load unhashed."""
    model = tmp_path / "model"
    model.mkdir()
    (tmp_path / "outside.yml").write_text("a: 1\n", encoding="utf-8")
    (model / "master.yml").write_text(f"General: {{}}\n{reference}\n", encoding="utf-8")
    with pytest.raises(ValueError, match="model folder"):
        pr.input_digest(model / "master.yml", {"case_id": "C1", "analysis": "statics"})


def test_input_digest_refuses_absolute_reference_outside(tmp_path):
    model = tmp_path / "model"
    model.mkdir()
    outside = tmp_path / "outside.yml"
    outside.write_text("a: 1\n", encoding="utf-8")
    (model / "master.yml").write_text(f"IncludeFile: {outside.as_posix()}\n", encoding="utf-8")
    with pytest.raises(ValueError, match="outside the model folder"):
        pr.input_digest(model / "master.yml", {"case_id": "C1", "analysis": "statics"})


@pytest.mark.parametrize("other_content", ("a: 1\n", "a: 2\n"))
def test_input_digest_binds_selected_master(tmp_path, other_content):
    approved = tmp_path / "approved.yml"
    other = tmp_path / "other.yml"
    approved.write_text("a: 1\n", encoding="utf-8")
    other.write_text(other_content, encoding="utf-8")
    case = {"case_id": "C1", "analysis": "statics"}

    assert pr.input_digest(approved, case) != pr.input_digest(other, case)


def test_input_digest_is_independent_of_preparation_directory(tmp_path):
    case = {"case_id": "C1", "analysis": "statics"}
    masters = []
    for name in ("prepared", "worker"):
        directory = tmp_path / name
        directory.mkdir()
        master = directory / "approved.yml"
        master.write_text("a: 1\n", encoding="utf-8")
        (directory / "other.yml").write_text("a: 2\n", encoding="utf-8")
        masters.append(master)

    expected = control_fingerprint(masters[0], case)
    assert pr.input_digest(masters[0], case) == expected
    assert pr.input_digest(masters[1], case) == expected


def test_case_ids_must_be_unique_and_safe():
    with pytest.raises(ValueError):
        pr.check_cases([{"case_id": "A", "analysis": "statics"}, {"case_id": "A", "analysis": "statics"}])
    with pytest.raises(ValueError):
        pr.check_cases([{"case_id": "../x", "analysis": "statics"}])
    with pytest.raises(ValueError):
        pr.check_cases([{"case_id": "A", "analysis": "fatigue"}])


# --------------------------------------------------------------------------- solver round trip

solver = pytest.mark.skipif(not orcaflex_api.available(), reason="OrcFxAPI not available")


def _native_qa(cases, root):
    """Synthetic approval controls for round-trip mechanics, not qualification.

    Fingerprints are independently prepared before worker execution. These
    fixtures test the contract and do not authenticate real engineering QA.
    """
    from tests.drilling_riser.global_model.runner_adapter import ADAPTER

    fingerprints = {}
    for case in cases:
        # A deliberately broken builder still needs an independently admitted
        # candidate identity to exercise the worker's build-failure path.
        if case.get("params", {}).get("break_build"):
            continue
        master = ADAPTER.build(case, root / case["case_id"] / "model")
        fingerprints[case["case_id"]] = control_fingerprint(master, case)
    return make_qa(cases, root / "qa", fingerprints, version="11.6c")


@solver
@pytest.mark.solver
def test_runner_round_trip_two_workers(tmp_path: Path):
    adapter = "tests.drilling_riser.global_model.runner_adapter:ADAPTER"
    cases = [
        {"case_id": "S-1", "analysis": "statics", "params": {}},
        {"case_id": "D-1", "analysis": "dynamics", "params": {"wave_height_m": 3.0}},
    ]
    out = pr.run_cases(cases, adapter=adapter, out_dir=tmp_path, max_workers=2, keep_sim=False,
                       pin="11.6", expected_dll="11.6c", qa=_native_qa(cases, tmp_path / "controls"))
    assert out["stop_reason"] is None
    by = {r["case_id"]: r for r in out["results"]}
    assert by["S-1"]["status"] == "ok" and by["D-1"]["status"] == "ok"
    bad_cases = [{"case_id": "BAD-1", "analysis": "statics", "params": {"break_build": True}}]
    bad = pr.run_cases(bad_cases, adapter=adapter, out_dir=tmp_path, max_workers=1,
                       qa=_native_qa(bad_cases, tmp_path / "bad-controls"))
    assert bad["results"][0]["status"] == "build_failed" and bad["results"][0]["attempt"] == 1  # no retry
    odd_cases = [{"case_id": "ODD-1", "analysis": "statics", "params": {"nonphysical": True}}]
    odd = pr.run_cases(odd_cases, adapter=adapter, out_dir=tmp_path, max_workers=1,
                       qa=_native_qa(odd_cases, tmp_path / "odd-controls"))
    assert odd["results"][0]["status"] == "nonphysical_static" and odd["results"][0]["retry"] is False
    ledger = [json.loads(x) for x in (tmp_path / "ledger.jsonl").read_text(encoding="utf-8").splitlines()]
    assert sorted(r["case_id"] for r in ledger) == ["BAD-1", "D-1", "ODD-1", "S-1"]
    for r in (by["S-1"], by["D-1"]):
        res = tmp_path / r["results_path"]
        assert pr.sha256_file(res) == r["results_sha256"]
        assert r["sim_sha256"] and r["sim_kept"] is None  # digest recorded, file not kept
        assert r["orcaflex_dll"] == "11.6c" and r["threads"] == 1
        assert r["timings_s"]["total"] > 0
    d = json.loads((tmp_path / by["D-1"]["results_path"]).read_text(encoding="utf-8"))
    assert d["channels"]["te_top_max_n"] >= d["channels"]["te_top_min_n"] > 0
    assert by["D-1"]["timings_s"]["dynamics"] > 0
    assert not list(tmp_path.rglob("*.sim"))


@solver
@pytest.mark.solver
def test_reextract_a_kept_sim_appends_a_ledger_record_and_refuses_a_changed_file(tmp_path: Path):
    from digitalmodel.solvers.orcaflex import sim_retention as sr

    adapter = "tests.drilling_riser.global_model.runner_adapter:ADAPTER"
    case = {"case_id": "S-2", "analysis": "statics", "params": {}}
    out = pr.run_cases([case], adapter=adapter, out_dir=tmp_path, max_workers=1, keep_sim=True,
                       qa=_native_qa([case], tmp_path / "controls"))
    rec = out["results"][0]
    assert rec["status"] == "ok" and (tmp_path / rec["sim_kept"]).exists()
    re = pr.reextract(case, adapter=adapter, out_dir=tmp_path, ledger_record=rec)
    assert re["status"] == "ok", re["message"]
    assert re["results_path"] == "results/S-2.reextract.json"
    assert re["input_sha256"] == rec["input_sha256"] and re["sim_sha256"] == rec["sim_sha256"]
    assert sr.latest_ok(tmp_path)["S-2"]["results_path"] == "results/S-2.reextract.json"
    (tmp_path / rec["sim_kept"]).write_bytes(b"changed")
    bad = pr.reextract(case, adapter=adapter, out_dir=tmp_path, ledger_record=rec, tag="again")
    assert bad["status"] == "extraction_failed" and "digest" in bad["message"]


# --------------------------------------------------------------------------- scheduling (no solver)

class _CountingPool(ThreadPoolExecutor):
    """Thread pool that records how many futures are outstanding (submitted, not yet done)."""

    created: list = []

    def __init__(self, max_workers):
        super().__init__(max_workers=max_workers)
        self.lock = threading.Lock()
        self.outstanding = 0
        self.max_outstanding = 0
        self.submitted: list[tuple[str, int]] = []
        _CountingPool.created.append(self)

    def submit(self, fn, case, **kw):
        with self.lock:
            self.outstanding += 1
            self.max_outstanding = max(self.max_outstanding, self.outstanding)
            self.submitted.append((case["case_id"], kw["attempt"]))
        fut = super().submit(fn, case, **kw)

        def _done(_):
            with self.lock:
                self.outstanding -= 1

        fut.add_done_callback(_done)
        return fut


@pytest.fixture
def counting_pool(monkeypatch):
    _CountingPool.created = []
    monkeypatch.setattr(pr, "_make_pool", _CountingPool)
    return _CountingPool


def _ok(case, *, attempt, **_):
    _time.sleep(0.01)
    return {"case_id": case["case_id"], "attempt": attempt, "status": "ok", "retry": False}


def _cases(n):
    return [{"case_id": f"C{i:02d}", "analysis": "statics"} for i in range(n)]


def test_in_flight_cases_never_exceed_the_worker_slots(monkeypatch, counting_pool, tmp_path):
    monkeypatch.setattr(pr, "run_one", _ok)
    out = pr.run_cases(_cases(12), adapter="x:y", out_dir=tmp_path, max_workers=2,
                       qa=make_qa(_cases(12), tmp_path / "qa", version="11.6c"))
    assert [r["status"] for r in out["results"]] == ["ok"] * 12
    (pool,) = counting_pool.created
    assert len(pool.submitted) == 12 and pool.max_outstanding <= 2


def test_early_stop_leaves_unsubmitted_cases_not_run(monkeypatch, counting_pool, tmp_path):
    def drift(case, *, attempt, **_):
        return {"case_id": case["case_id"], "attempt": attempt, "status": "version_drift", "retry": False}

    monkeypatch.setattr(pr, "run_one", drift)
    out = pr.run_cases(_cases(6), adapter="x:y", out_dir=tmp_path, max_workers=1,
                       qa=make_qa(_cases(6), tmp_path / "qa", version="11.6c"))
    assert out["stop_reason"] == "solver version drift from the pin"
    (pool,) = counting_pool.created
    assert pool.submitted == [("C00", 1)]  # nothing submitted after the stop rule tripped
    by = {r["case_id"]: r for r in out["results"]}
    assert by["C00"]["status"] == "version_drift"
    assert all(by[f"C{i:02d}"]["status"] == "not_run" and by[f"C{i:02d}"]["attempt"] == 0 for i in range(1, 6))


def test_broken_pool_is_replaced_and_the_lost_case_retried(monkeypatch, counting_pool, tmp_path):
    def flaky(case, *, attempt, **_):
        if case["case_id"] == "C01" and attempt == 1:
            raise BrokenProcessPool("a worker died")
        return _ok(case, attempt=attempt)

    monkeypatch.setattr(pr, "run_one", flaky)
    out = pr.run_cases(_cases(5), adapter="x:y", out_dir=tmp_path, max_workers=2,
                       qa=make_qa(_cases(5), tmp_path / "qa", version="11.6c"))
    assert out["stop_reason"] is None
    assert [r["status"] for r in out["results"]] == ["ok"] * 5
    assert {r["case_id"]: r["attempt"] for r in out["results"]}["C01"] == 2
    assert len(counting_pool.created) == 2  # a new pool after the break
    ledger = [json.loads(x) for x in (tmp_path / "ledger.jsonl").read_text(encoding="utf-8").splitlines()]
    assert any(r["case_id"] == "C01" and r["status"] == "infra_fault" for r in ledger)


def test_a_pool_that_keeps_breaking_ends_the_batch_cleanly(monkeypatch, counting_pool, tmp_path):
    def dead(case, *, attempt, **_):
        raise BrokenProcessPool("a worker died")

    monkeypatch.setattr(pr, "run_one", dead)
    monkeypatch.setattr(pr.BatchGuard, "__init__", lambda self, n, fail_fraction=1.0: (
        setattr(self, "limit", n), setattr(self, "failed", 0), setattr(self, "licence_run", 0),
        setattr(self, "stop_reason", None))[0])
    out = pr.run_cases(_cases(8), adapter="x:y", out_dir=tmp_path, max_workers=2, max_attempts=10,
                       qa=make_qa(_cases(8), tmp_path / "qa", version="11.6c"))
    assert out["stop_reason"] == f"worker pool broken {pr.MAX_POOL_RESTARTS + 1} times"
    assert len(counting_pool.created) == pr.MAX_POOL_RESTARTS + 1
    assert len(out["results"]) == 8 and all(r["status"] in ("infra_fault", "not_run") for r in out["results"])


def test_input_digest_covers_non_yaml_model_files(tmp_path):
    (tmp_path / "master.yml").write_text("a: 1\n", encoding="utf-8")
    (tmp_path / "data").mkdir()
    (tmp_path / "data" / "table.csv").write_text("1,2\n", encoding="utf-8")
    case = {"case_id": "A", "analysis": "statics"}
    d0 = pr.input_digest(tmp_path / "master.yml", case)
    (tmp_path / "data" / "table.csv").write_text("1,3\n", encoding="utf-8")
    assert pr.input_digest(tmp_path / "master.yml", case) != d0


def test_failed_case_leaves_no_orphan_sim_when_not_kept(monkeypatch, tmp_path):
    class Model:
        def __init__(self, path, *, threadCount):
            assert threadCount == 1
            self.state = "static"
            self.threadCount = 1

        def CalculateStatics(self):  # noqa: N802
            pass

        def SaveSimulation(self, path):  # noqa: N802
            Path(path).write_bytes(b"sim")

    ofx = SimpleNamespace(Model=Model, ModelState=SimpleNamespace(InStaticState="static"))

    class Adapter:
        def build(self, case, model_dir):
            model_dir.mkdir(parents=True)
            (model_dir / "master.yml").write_text("a: 1\n", encoding="utf-8")
            return model_dir / "master.yml"

        def extract(self, model, case):
            raise ValueError("extraction broke")

    monkeypatch.setattr(pr, "_api", lambda pin, dll: (ofx, "11.6c"))
    monkeypatch.setattr(pr, "_adapter", lambda path: Adapter())
    case = {"case_id": "F1", "analysis": "statics"}
    prepared = Adapter().build(case, tmp_path / "prepared")
    rec = pr.run_one(case, adapter="x:y", out_dir=str(tmp_path),
                     admitted_input_sha256=control_fingerprint(prepared, case),
                     qa_evidence_sha256="synthetic-approved-record")
    assert rec["status"] == "extraction_failed" and rec["sim_kept"] is None
    assert not (tmp_path / "work" / "F1" / "F1.sim").exists()
    assert not (tmp_path / "work" / "F1" / "model").exists()


@pytest.mark.parametrize("filename", ("test_campaign.py", "test_w5_channels.py"))
def test_native_batch_callers_supply_qa_context(filename):
    import ast

    tree = ast.parse(Path(__file__).with_name(filename).read_text())
    calls = [node for node in ast.walk(tree) if isinstance(node, ast.Call)
             and isinstance(node.func, ast.Attribute) and node.func.attr == "run_cases"]
    assert calls
    assert all(any(keyword.arg == "qa" for keyword in call.keywords) for call in calls)


@pytest.mark.parametrize("error", (ImportError("missing adapter"), AttributeError("missing adapter")))
def test_adapter_resolution_failure_is_a_load_failure(monkeypatch, tmp_path, error):
    def fail(_):
        raise error

    monkeypatch.setattr(pr, "_adapter", fail)
    rec = pr.run_one(_cases(1)[0], adapter="x:y", out_dir=str(tmp_path),
                     admitted_input_sha256="synthetic-input", qa_evidence_sha256="synthetic-evidence")
    assert rec["status"] == "load_failed"
    assert rec["retry"] is False


@pytest.mark.parametrize("refresh_at", ("signature", "validation-return"))
def test_replaced_request_cannot_admit_replacement_inputs(monkeypatch, tmp_path, refresh_at):
    case = _cases(1)[0]
    original = tmp_path / "original" / "master.yml"
    original.parent.mkdir()
    original.write_text("synthetic: original\n", encoding="utf-8")
    replacement = tmp_path / "replacement" / "master.yml"
    replacement.parent.mkdir()
    replacement.write_text("synthetic: replacement\n", encoding="utf-8")
    original_digest = control_fingerprint(original, case)
    replacement_digest = control_fingerprint(replacement, case)
    qa = make_qa([case], tmp_path / "qa", {case["case_id"]: original_digest}, version="11.6c")
    replacement_request = replace(qa.requests[case["case_id"]], input_sha256=replacement_digest)
    verifying, refreshed = threading.Event(), threading.Event()
    verify = qa.verify_signature
    validate = AdmissionContext.validate

    def refresh():
        assert verifying.wait(timeout=5)
        qa.requests[case["case_id"]] = replacement_request
        refreshed.set()

    def verify_while_refreshing(payload, signature):
        verifying.set()
        assert refreshed.wait(timeout=5)
        return verify(payload, signature)

    def refresh_after_validation(self, candidate, version):
        binding = validate(self, candidate, version)
        verifying.set()
        assert refreshed.wait(timeout=5)
        return binding

    if refresh_at == "signature":
        qa = replace(qa, verify_signature=verify_while_refreshing)
    else:
        monkeypatch.setattr(AdmissionContext, "validate", refresh_after_validation)
    with ThreadPoolExecutor(max_workers=1) as pool:
        refresh_future = pool.submit(refresh)
        _, bindings = pr.check_cases([case], qa=qa)
        refresh_future.result(timeout=5)

    def build(candidate, directory):
        directory.mkdir(parents=True)
        master = directory / "master.yml"
        master.write_bytes(replacement.read_bytes())
        return master

    def native_access(*_):
        pytest.fail("replacement inputs reached native access")

    monkeypatch.setattr(pr, "_adapter", lambda _: SimpleNamespace(build=build))
    monkeypatch.setattr(pr, "_api", native_access)
    rec = pr.run_one(case, adapter="x:y", out_dir=str(tmp_path / "worker"),
                     **bindings[case["case_id"]])
    assert rec["status"] == "admission_failed"
    assert rec["retry"] is False
    assert "B2" in rec["message"]
    assert bindings[case["case_id"]]["admitted_input_sha256"] == original_digest


@pytest.mark.parametrize("operation", ("build", "hash"))
@pytest.mark.parametrize("error, status, retry", (
    (OSError("transient file failure"), "infra_fault", True),
    (FileNotFoundError("model file unavailable"), "infra_fault", True),
    (PermissionError("model file temporarily inaccessible"), "infra_fault", True),
    (ValueError("invalid model"), "build_failed", False),
    (AdmissionRefused("B2", "unapproved inputs"), "build_failed", False),
))
def test_pre_native_file_errors_keep_retry_policy(monkeypatch, tmp_path, operation, error, status, retry):
    def fail(*_):
        raise error

    def native_access(*_):
        pytest.fail("a failed build or hash reached native access")

    monkeypatch.setattr(pr, "_adapter", lambda _: SimpleNamespace(
        build=fail if operation == "build" else lambda *args: tmp_path / "master.yml"))
    if operation == "hash":
        monkeypatch.setattr(pr, "input_digest", fail)
    monkeypatch.setattr(pr, "_api", native_access)
    rec = pr.run_one(_cases(1)[0], adapter="x:y", out_dir=str(tmp_path),
                     admitted_input_sha256="synthetic-input", qa_evidence_sha256="synthetic-evidence")
    assert rec["status"] == status
    assert rec["retry"] is retry
    assert str(error) in rec["message"]


@pytest.mark.parametrize("status, expected, retry", (
    (17, "infra_fault", True), (18, "infra_fault", True), (19, "load_failed", False),
))
def test_native_file_status_keeps_retry_policy(monkeypatch, tmp_path, status, expected, retry):
    class FileFailure(Exception):
        pass

    def load(_, *, threadCount):
        assert threadCount == 1
        error = FileFailure("native file unavailable")
        error.status = status
        raise error

    def build(case, directory):
        directory.mkdir(parents=True)
        master = directory / "master.yml"
        master.write_text("synthetic: model\n", encoding="utf-8")
        return master

    case = _cases(1)[0]
    fingerprint = control_fingerprint(build(case, tmp_path / "prepared"), case)
    api = SimpleNamespace(Model=load, stFileReadError=17, stFileWriteError=18)
    monkeypatch.setattr(pr, "_adapter", lambda _: SimpleNamespace(build=build))
    monkeypatch.setattr(pr, "_api", lambda *_: (api, "11.6c"))
    rec = pr.run_one(case, adapter="x:y", out_dir=str(tmp_path / "worker"),
                     admitted_input_sha256=fingerprint, qa_evidence_sha256="synthetic-evidence")
    assert rec["status"] == expected
    assert rec["retry"] is retry
    assert rec["phase"] == "load"


def test_pre_native_io_retries_stop_at_attempt_limit(monkeypatch, counting_pool, tmp_path):
    def build(*_):
        raise OSError("transient file failure")

    monkeypatch.setattr(pr, "_adapter", lambda _: SimpleNamespace(build=build))
    cases = _cases(1)
    result = pr.run_cases(cases, adapter="x:y", out_dir=tmp_path / "worker", max_workers=1,
                          max_attempts=3, qa=make_qa(cases, tmp_path / "qa", version="11.6c"))
    record = result["results"][0]
    assert record["status"] == "infra_fault"
    assert record["attempt"] == 3
    ledger = [json.loads(line) for line in
              (tmp_path / "worker" / "ledger.jsonl").read_text().splitlines()]
    assert [item["attempt"] for item in ledger] == [1, 2, 3]


def test_worker_receives_the_validated_evidence_digest(monkeypatch, counting_pool, tmp_path):
    cases = _cases(1)
    qa = make_qa(cases, tmp_path / "qa", version="11.6c")
    validate = AdmissionContext.validate
    validated = {}

    def mutate_after_validation(self, case, version):
        binding = validate(self, case, version)
        validated[case["case_id"]] = binding.qa_evidence_sha256
        self.requests[case["case_id"]].record["deviations"].append({"disposition": "changed"})
        return binding

    def worker(case, **kwargs):
        assert kwargs["qa_evidence_sha256"] == validated[case["case_id"]]
        return _ok(case, **kwargs)

    monkeypatch.setattr(AdmissionContext, "validate", mutate_after_validation)
    monkeypatch.setattr(pr, "run_one", worker)
    result = pr.run_cases(cases, adapter="x:y", out_dir=tmp_path, max_workers=1, qa=qa)
    assert result["results"][0]["status"] == "ok"


def test_shared_qa_controls_select_both_consumer_shards():
    import runpy

    root = Path(__file__).resolve().parents[3]
    detector = runpy.run_path(str(root / "scripts/ci/detect_touched_domains.py"))
    domains = detector["parse_domains"](root / "tests/DOMAINS.md")
    selected = detector["touched_domains"](["tests/solvers/orcaflex/qa_fixtures.py"], domains)
    assert {domain.name for domain in selected} == {"orcaflex-solver", "subsea"}


# --------------------------------------------------------------------------- run evidence (#2520)


def test_dynamics_rate_is_wall_time_per_simulated_second():
    """Hand value: build-up from -10 s to stop 590 s is 600 s; 120 s wall / 600 s = 0.2 s/s."""
    model = SimpleNamespace(simulationTimeStatus=SimpleNamespace(StartTime=-10.0, StopTime=590.0))
    rec = pr.dynamics_rate(model, 120.0)
    assert rec["simulated_duration_s"] == 600.0
    assert rec["wall_s_per_simulated_s"] == pytest.approx(0.2, rel=1e-12)
    assert rec["reason"] is None


@pytest.mark.parametrize(("start", "stop"), [(None, 10.0), (0.0, 0.0), (5.0, 1.0), (0.0, float("nan"))])
def test_dynamics_rate_refuses_to_assume_a_duration(start, stop):
    model = SimpleNamespace(simulationTimeStatus=SimpleNamespace(StartTime=start, StopTime=stop))
    rec = pr.dynamics_rate(model, 12.0)
    assert rec["wall_s_per_simulated_s"] is None and rec["simulated_duration_s"] is None
    assert rec["reason"]


def _run_d9(monkeypatch, tmp_path, *, current=92.0, stop=92.0, py_warning=True, model_warnings=None,
            load_error=None, complete=True):
    """Dynamics case D9 on a fake OrcFxAPI: start -8 s, stop 92 s unless overridden."""
    import warnings as _warnings

    class Model:
        def __init__(self, path, *, threadCount):
            loading_input = str(path).endswith(".yml")
            if loading_input and py_warning:
                _warnings.warn("synthetic load message", UserWarning)
            if loading_input and load_error is not None:
                raise load_error
            self.warnings = model_warnings if loading_input and model_warnings is not None else ()
            if complete is not None:
                self.simulationComplete = complete
            self.state = "stopped"
            self.threadCount = threadCount
            self.simulationTimeStatus = SimpleNamespace(StartTime=-8.0, StopTime=stop, CurrentTime=current)

        def CalculateStatics(self):  # noqa: N802
            pass

        def RunSimulation(self):  # noqa: N802
            pass

        def SaveSimulation(self, path):  # noqa: N802
            Path(path).write_bytes(b"sim")

    ofx = SimpleNamespace(Model=Model, ModelState=SimpleNamespace(
        SimulationStopped="stopped", SimulationStoppedUnstable="unstable"))

    class Adapter:
        def build(self, case, model_dir):
            model_dir.mkdir(parents=True)
            (model_dir / "master.yml").write_text("a: 1\n", encoding="utf-8")
            return model_dir / "master.yml"

        def extract(self, model, case):
            return {"x": 1.0}

    monkeypatch.setattr(pr, "_api", lambda pin, dll: (ofx, "11.6c"))
    monkeypatch.setattr(pr, "_adapter", lambda path: Adapter())
    case = {"case_id": "D9", "analysis": "dynamics"}
    prepared = Adapter().build(case, tmp_path / "prepared")
    return pr.run_one(case, adapter="x:y", out_dir=str(tmp_path),
                      admitted_input_sha256=control_fingerprint(prepared, case),
                      qa_evidence_sha256="synthetic-approved-record")


def test_run_one_records_load_route_messages_and_dynamics_rate(monkeypatch, tmp_path):
    rec = _run_d9(monkeypatch, tmp_path)
    assert rec["status"] == "ok", rec["message"]
    assert rec["load_evidence"] == {"route": pr.LOAD_ROUTE, "pin": "11.6", "orcaflex_dll": "11.6c",
                                    "messages": ["UserWarning: synthetic load message"],
                                    "model_warnings_reason": None}
    dyn = rec["dynamics_evidence"]
    assert dyn["simulated_duration_s"] == 100.0  # 92 - (-8)
    assert dyn["wall_s_per_simulated_s"] == pytest.approx(dyn["wall_s"] / 100.0, abs=1e-5)
    json.dumps(rec, allow_nan=False)


def test_run_one_records_orcaflex_model_warnings(monkeypatch, tmp_path):
    """Review r1 point 3: OrcaFlex messages live in Model.warnings, not Python warnings."""
    rec = _run_d9(monkeypatch, tmp_path, py_warning=False, model_warnings=("from model",))
    assert rec["status"] == "ok", rec["message"]
    assert rec["load_evidence"]["messages"] == ["OrcaFlex: from model"]


def test_failed_load_keeps_route_and_warnings(monkeypatch, tmp_path):
    """Review r1 point 3: warn, then raise RuntimeError("bad file") during load."""
    rec = _run_d9(monkeypatch, tmp_path, load_error=RuntimeError("bad file"))
    assert rec["status"] == "load_failed" and "bad file" in rec["message"]
    assert rec["load_evidence"] == {"route": pr.LOAD_ROUTE, "pin": "11.6", "orcaflex_dll": "11.6c",
                                    "messages": ["UserWarning: synthetic load message"],
                                    "model_warnings_reason": None}
    assert rec["dynamics_evidence"] is None


def test_incomplete_dynamics_gets_no_rate(monkeypatch, tmp_path):
    """Review r1 point 4: CurrentTime 2 s of -8..92 s; only 2 - (-8) = 10 s ran, so
    wall / 100 would understate the observed rate tenfold. Wall time and reason only."""
    rec = _run_d9(monkeypatch, tmp_path, current=2.0)
    assert rec["status"] == "verify_failed"
    dyn = rec["dynamics_evidence"]
    assert dyn["wall_s"] >= 0.0 and "not verified complete" in dyn["reason"]
    assert dyn["wall_s_per_simulated_s"] is None and dyn["simulated_duration_s"] is None


def test_non_finite_stop_time_fails_verification_and_ledger_is_strict_json(monkeypatch, tmp_path):
    """Review r1 point 5: NaN < x is False, so NaN StopTime passed the old check."""
    nan = float("nan")
    rec = _run_d9(monkeypatch, tmp_path / "a", current=nan, stop=nan)
    assert rec["status"] == "verify_failed" and "a finite time is required" in rec["message"]
    assert rec["dynamics_evidence"]["wall_s_per_simulated_s"] is None
    json.dumps(rec, allow_nan=False)  # RFC 8259 section 6: no NaN
    rec = _run_d9(monkeypatch, tmp_path / "b", current=92.0, stop=nan)
    assert rec["status"] == "verify_failed" and "StopTime" in rec["message"]
    json.dumps(rec, allow_nan=False)


def test_paused_simulation_inside_time_tolerance_fails_verification(monkeypatch, tmp_path):
    """Review r2 point 2: a paused run saved and reopened is also SimulationStopped.
    CurrentTime 91.9999995 s misses StopTime 92 s by 0.0000005 s, inside the
    0.000001 s tolerance, so only simulationComplete can refuse it."""
    for sub, complete in (("false", False), ("missing", None), ("truthy", 1)):
        rec = _run_d9(monkeypatch, tmp_path / sub, current=91.9999995, complete=complete)
        assert rec["status"] == "verify_failed" and "simulationComplete" in rec["message"], sub
        dyn = rec["dynamics_evidence"]
        assert dyn["wall_s"] >= 0.0 and "not verified complete" in dyn["reason"]
        assert dyn["wall_s_per_simulated_s"] is None and dyn["simulated_duration_s"] is None
        json.dumps(rec, allow_nan=False)


def test_unreadable_model_warnings_keeps_the_reason():
    """Review r2 note R1.3: a raising Model.warnings property is reported, not read as empty."""
    class Model:
        @property
        def warnings(self):
            raise AttributeError("no warnings in this binding")

    assert pr.model_warnings(Model()) == (
        [], "Model.warnings not readable: AttributeError: no warnings in this binding")


def test_dynamics_rate_stores_non_finite_times_as_null():
    model = SimpleNamespace(simulationTimeStatus=SimpleNamespace(StartTime=-8.0, StopTime=float("nan")))
    rec = pr.dynamics_rate(model, 12.0)
    assert rec["simulated_stop_s"] is None and rec["simulated_start_s"] == -8.0
    assert "nan" in rec["reason"] and json.loads(json.dumps(rec, allow_nan=False))["simulated_stop_s"] is None


def test_statics_run_records_no_dynamics_rate(monkeypatch, tmp_path):
    class Model:
        def __init__(self, path, *, threadCount):
            self.state = "static"
            self.threadCount = threadCount

        def CalculateStatics(self):  # noqa: N802
            pass

        def SaveSimulation(self, path):  # noqa: N802
            Path(path).write_bytes(b"sim")

    ofx = SimpleNamespace(Model=Model, ModelState=SimpleNamespace(InStaticState="static"))

    class Adapter:
        def build(self, case, model_dir):
            model_dir.mkdir(parents=True)
            (model_dir / "master.yml").write_text("a: 1\n", encoding="utf-8")
            return model_dir / "master.yml"

        def extract(self, model, case):
            return {}

    monkeypatch.setattr(pr, "_api", lambda pin, dll: (ofx, "11.6c"))
    monkeypatch.setattr(pr, "_adapter", lambda path: Adapter())
    case = {"case_id": "S9", "analysis": "statics"}
    prepared = Adapter().build(case, tmp_path / "prepared")
    rec = pr.run_one(case, adapter="x:y", out_dir=str(tmp_path),
                     admitted_input_sha256=control_fingerprint(prepared, case),
                     qa_evidence_sha256="synthetic-approved-record")
    assert rec["status"] == "ok", rec["message"]
    assert rec["load_evidence"]["messages"] == [] and rec["dynamics_evidence"] is None
