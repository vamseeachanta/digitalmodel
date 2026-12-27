"""Runner, environment, busy-guard, privacy and compare tests (#2300)."""

from __future__ import annotations

import json
import math
import os
import platform

import pytest

from digitalmodel.solvers.benchmark import compare, env, runner

IDLE = lambda: {"avg_pct": 1.0, "max_core_pct": 5.0}  # noqa: E731


def _case(name, outcomes, solver_version="1.0"):
    """A fake case whose run() returns the queued outcomes in order."""
    queue = list(outcomes)

    def run(work_dir, variant):
        assert work_dir.is_dir()
        return queue.pop(0)

    return runner.Case(name=name, solver=name, variants=[1], run=run,
                       version=lambda: solver_version, rel_tol=1e-6, abs_tol=0.0)


def _ok(wall, value):
    return {"ok": True, "wall_s": wall, "solve_s": wall - 1,
            "fingerprint": {"x": value}, "threads_observed": 1}


def _run(cases, tmp_path, **kw):
    kw.setdefault("load_sampler", IDLE)
    kw.setdefault("warmup", 0)
    return runner.run_pack(cases, tmp_path, machine_label="m1", **kw)


def test_run_pack_aggregates_repeats(tmp_path):
    case = _case("fake", [_ok(10, 1.0), _ok(12, 1.0), _ok(11, 1.0)])
    receipt = _run([case], tmp_path, repeats=3)
    (entry,) = receipt["results"]
    assert entry["case"] == "fake" and entry["variant"] == 1
    assert entry["n_ok"] == 3
    assert entry["wall_s"] == {"median": 11, "min": 10, "max": 12}
    assert entry["solve_s"] == {"median": 10, "min": 9, "max": 11}
    assert entry["fingerprint"] == {"x": 1.0}
    assert entry["fingerprint_consistent"] is True
    assert entry["threads_observed"] == [1]
    assert entry["solver_version"] == "1.0"
    assert entry["baseline_eligible"] is True
    assert receipt["ok"] is True
    assert receipt["machine_label"] == "m1"
    assert receipt["pack_version"] == runner.PACK_VERSION


def test_warmup_runs_are_discarded(tmp_path):
    case = _case("fake", [_ok(99, 1.0), _ok(10, 1.0)])
    entry = _run([case], tmp_path, repeats=1, warmup=1)["results"][0]
    assert entry["n_ok"] == 1
    assert entry["wall_s"]["median"] == 10
    assert entry["warmup"] == 1


def test_inconsistent_fingerprint_is_flagged(tmp_path):
    case = _case("fake", [_ok(10, 1.0), _ok(10, 2.0)])
    receipt = _run([case], tmp_path, repeats=2)
    assert receipt["results"][0]["fingerprint_consistent"] is False
    assert receipt["ok"] is False


@pytest.mark.parametrize("fingerprint", [{}, {"x": math.nan}, {"x": math.inf}, None])
def test_missing_or_nonfinite_fingerprint_fails_the_repeat(tmp_path, fingerprint):
    outcome = {"ok": True, "wall_s": 1, "solve_s": 1, "fingerprint": fingerprint}
    entry = _run([_case("fake", [outcome])], tmp_path, repeats=1)["results"][0]
    assert entry["n_ok"] == 0
    assert "fingerprint" in entry["errors"][0]


def test_failed_repeat_fails_receipt_and_keeps_error(tmp_path):
    case = _case("fake", [_ok(10, 1.0), {"ok": False, "error": "licence"}])
    receipt = _run([case], tmp_path, repeats=2)
    entry = receipt["results"][0]
    assert entry["n_ok"] == 1
    assert entry["errors"] == ["licence"]
    assert receipt["ok"] is False


def test_exception_in_case_is_recorded_not_raised(tmp_path):
    def boom(work_dir, variant):
        raise RuntimeError("no solver")

    case = runner.Case("fake", "fake", [1], boom, lambda: None)
    receipt = _run([case], tmp_path, repeats=1)
    assert "RuntimeError: no solver" in receipt["results"][0]["errors"][0]


@pytest.mark.parametrize("load", [
    {"avg_pct": 55.0, "max_core_pct": 90.0},   # whole host busy
    {"avg_pct": 2.0, "max_core_pct": 99.0},    # one saturated core, diluted average
])
def test_busy_host_is_refused(tmp_path, load):
    case = _case("fake", [_ok(10, 1.0)])
    receipt = _run([case], tmp_path, repeats=1, load_sampler=lambda: load)
    entry = receipt["results"][0]
    assert entry["n_ok"] == 0
    assert entry["skipped"].startswith("host busy")
    assert receipt["ok"] is False


def test_busy_check_runs_before_every_repeat(tmp_path):
    loads = iter([{"avg_pct": 1.0, "max_core_pct": 5.0},
                  {"avg_pct": 60.0, "max_core_pct": 95.0}])
    case = _case("fake", [_ok(10, 1.0), _ok(10, 1.0)])
    entry = _run([case], tmp_path, repeats=2, load_sampler=lambda: next(loads))
    entry = entry["results"][0]
    assert entry["n_ok"] == 1
    assert entry["skipped"].startswith("host busy")


def test_busy_host_allowed_is_not_baseline_eligible(tmp_path):
    busy = {"avg_pct": 55.0, "max_core_pct": 90.0}
    case = _case("fake", [_ok(10, 1.0)])
    receipt = _run([case], tmp_path, repeats=1, load_sampler=lambda: busy,
                   allow_busy=True)
    entry = receipt["results"][0]
    assert entry["n_ok"] == 1
    assert entry["load_before"] == [busy]
    assert entry["baseline_eligible"] is False


def test_concurrent_pack_runs_are_locked_out(tmp_path):
    lock = tmp_path / "bench.lock"
    with runner.pack_lock(lock):
        with pytest.raises(RuntimeError, match="another benchmark"):
            with runner.pack_lock(lock):
                pass
    with runner.pack_lock(lock):  # released after exit
        pass


def test_receipt_is_json_serialisable_and_has_no_hostname(tmp_path):
    case = _case("fake", [_ok(10, 1.0)])
    receipt = _run([case], tmp_path, repeats=1)
    text = json.dumps(receipt)
    assert "host" not in receipt
    assert platform.node() not in text


def test_errors_are_sanitised(tmp_path):
    node = platform.node()
    case = _case("fake", [{"ok": False,
                           "error": f"{node} cannot reach 1055@lic01 in C:\\Users\\bob\\x"}])  # identifier-gate: example
    entry = _run([case], tmp_path, repeats=1)["results"][0]
    error = entry["errors"][0]
    assert node not in error and "lic01" not in error
    assert "\\Users\\bob" not in error
    assert error.startswith("<host>") and "<licence-server>" in error


def test_only_allowlisted_detail_keys_survive(tmp_path):
    outcome = _ok(10, 1.0)
    outcome.update(stdout="secret", licence_env={"X": "1055@lic"}, input_sha256="ab")
    entry = _run([_case("fake", [outcome])], tmp_path, repeats=1)["results"][0]
    text = json.dumps(entry)
    assert "secret" not in text and "1055@lic" not in text
    assert entry["input_sha256"] == "ab"


def test_environment_fields():
    info = env.machine_environment()
    for key in ("os", "cpu_model", "logical_cores", "physical_cores", "ram_gb",
                "python"):
        assert key in info
    assert info["logical_cores"] >= 1
    assert platform.node() not in json.dumps(info)


def test_cpu_load_sample_shape():
    sample = env.sample_cpu_load(interval=0.2)
    if sample is not None:
        assert 0.0 <= sample["avg_pct"] <= 100.0
        assert sample["avg_pct"] <= sample["max_core_pct"] + 1e-9


# ---------------------------------------------------------------- compare


def _receipt(results, version="1"):
    return {"pack_version": version, "machine_label": "m", "results": results}


def _entry(case, wall, fp, sv="1.0", rel=1e-6, ab=0.0, variant=1, n_ok=1,
           eligible=True):
    return {"case": case, "variant": variant, "solver_version": sv,
            "rel_tol": rel, "abs_tol": ab, "n_ok": n_ok,
            "solve_s": {"median": wall}, "fingerprint": fp,
            "fingerprint_consistent": True, "baseline_eligible": eligible}


def test_compare_ok_slower_and_mismatch():
    base = _receipt([_entry("a", 10, {"x": 1.0}), _entry("b", 10, {"x": 1.0}),
                     _entry("c", 10, {"x": 1.0})])
    new = _receipt([_entry("a", 10.5, {"x": 1.0 + 1e-9}),
                    _entry("b", 13, {"x": 1.0}),
                    _entry("c", 10, {"x": 1.1})])
    rows = {r["case"]: r for r in compare.compare(new, base)["rows"]}
    assert rows["a"]["fingerprint"] == "MATCH" and rows["a"]["timing"] == "OK"
    assert rows["b"]["timing"] == "SLOWER"
    assert rows["b"]["time_ratio"] == pytest.approx(1.3)
    assert rows["c"]["fingerprint"] == "MISMATCH"


def test_compare_abs_tol_covers_near_zero_values():
    base = _receipt([_entry("a", 10, {"x": 0.0}, ab=1e-9)])
    new = _receipt([_entry("a", 10, {"x": 5e-10}, ab=1e-9)])
    assert compare.compare(new, base)["rows"][0]["fingerprint"] == "MATCH"


def test_compare_version_change_is_reported_not_failed():
    base = _receipt([_entry("a", 10, {"x": 1.0}, sv="1.0")])
    new = _receipt([_entry("a", 10, {"x": 1.1}, sv="2.0")])
    result = compare.compare(new, base)
    assert result["rows"][0]["fingerprint"] == "VERSION_CHANGED"
    assert result["ok"] is True


def test_compare_version_change_does_not_waive_failure():
    base = _receipt([_entry("a", 10, {"x": 1.0}, sv="1.0")])
    new = _receipt([_entry("a", 10, {}, sv="2.0", n_ok=0)])
    result = compare.compare(new, base)
    assert result["rows"][0]["fingerprint"] == "FAILED"
    assert result["ok"] is False


def test_compare_refuses_different_pack_versions():
    with pytest.raises(ValueError, match="pack version"):
        compare.compare(_receipt([], "1"), _receipt([], "2"))


def test_compare_refuses_ineligible_baseline():
    base = _receipt([_entry("a", 10, {"x": 1.0}, eligible=False)])
    with pytest.raises(ValueError, match="baseline"):
        compare.compare(_receipt([_entry("a", 10, {"x": 1.0})]), base)


def test_compare_missing_case_is_listed():
    base = _receipt([_entry("a", 10, {"x": 1.0})])
    result = compare.compare(_receipt([]), base)
    assert result["rows"][0]["fingerprint"] == "MISSING"
    assert result["ok"] is False


# ------------------------------------------------- code-review r1 findings


def test_compare_rejects_incomplete_new_run():
    base = _receipt([_entry("a", 10, {"x": 1.0})])
    new_entry = _entry("a", 10, {"x": 1.0})
    new_entry["complete"] = False
    result = compare.compare(_receipt([new_entry]), base)
    assert result["rows"][0]["fingerprint"] == "FAILED"
    assert result["ok"] is False


def test_compare_input_change_fails():
    base_e = _entry("a", 10, {"x": 1.0})
    base_e["input_sha256"] = "aaa"
    new_e = _entry("a", 10, {"x": 1.0})
    new_e["input_sha256"] = "bbb"
    result = compare.compare(_receipt([new_e]), _receipt([base_e]))
    assert result["rows"][0]["fingerprint"] == "INPUT_CHANGED"
    assert result["ok"] is False


def test_compare_timing_basis_change_is_not_timed():
    base_e = _entry("a", 10, {"x": 1.0})
    base_e["timing_basis"] = "solver"
    new_e = _entry("a", 10, {"x": 1.0})
    new_e["timing_basis"] = "process"
    row = compare.compare(_receipt([new_e]), _receipt([base_e]))["rows"][0]
    assert row["timing"] == "NOT_COMPARABLE"


def test_compare_zero_baseline_time_does_not_crash():
    row = compare.compare(_receipt([_entry("a", 1, {"x": 1.0})]),
                          _receipt([_entry("a", 0.0, {"x": 1.0})]))["rows"][0]
    assert row["timing"] == "NOT_COMPARABLE"


def test_thread_count_must_match_variant(tmp_path):
    outcome = _ok(10, 1.0)
    outcome["threads_observed"] = 1
    case = runner.Case("fake", "fake", [4], lambda w, v: dict(outcome), lambda: "1")
    entry = _run([case], tmp_path, repeats=1, cores=8)["results"][0]
    assert entry["n_ok"] == 0
    assert "thread" in entry["errors"][0]


@pytest.mark.parametrize("solve", [None, 0.0, -1.0, math.nan])
def test_missing_or_invalid_solve_time_fails_the_repeat(tmp_path, solve):
    outcome = _ok(10, 1.0)
    outcome["solve_s"] = solve
    entry = _run([_case("fake", [outcome])], tmp_path, repeats=1)["results"][0]
    assert entry["n_ok"] == 0
    assert "solve" in entry["errors"][0]


@pytest.mark.parametrize("text", [
    "open C:/Users/bob/model.dat failed",  # identifier-gate: example
    "open D:\\projects\\client\\model.dat failed",  # identifier-gate: example
    "open \\\\fileserver\\Jobs\\B1\\model.dat failed",  # identifier-gate: example
    "open /mnt/client/model.dat failed",
])
def test_sanitise_strips_absolute_paths_to_basename(text):
    out = runner.sanitise(text)
    assert "model.dat" in out
    for leaked in ("bob", "projects", "client", "fileserver", "Jobs", "/mnt"):
        assert leaked not in out


def test_sanitise_strips_configured_licence_hosts(monkeypatch):
    monkeypatch.setenv("ANSYSLMD_LICENSE_FILE", "1055@lic-a;1055@lic-b")
    monkeypatch.setenv("ORCINA_LICENSE_FILE", "lic-c")
    out = runner.sanitise("cannot reach lic-a or lic-b or lic-c")
    assert "lic-a" not in out and "lic-b" not in out and "lic-c" not in out


def test_note_is_sanitised(tmp_path):
    outcome = _ok(10, 1.0)
    outcome["note"] = f"ran on {platform.node()}"
    entry = _run([_case("fake", [outcome])], tmp_path, repeats=1)["results"][0]
    assert platform.node() not in entry["repeats"][0]["note"]


def test_environment_os_has_no_build_identity():
    assert "@" not in env.machine_environment()["os"]


def test_stale_lock_from_dead_process_is_taken_over(tmp_path):
    lock = tmp_path / "bench.lock"
    lock.write_text("999999999")  # no such pid
    with runner.pack_lock(lock):
        assert lock.read_text() == str(os.getpid())


def test_lock_release_does_not_remove_another_owners_lock(tmp_path):
    lock = tmp_path / "bench.lock"
    with runner.pack_lock(lock):
        lock.write_text("1")  # replaced by another owner mid-run
    assert lock.exists()


def test_default_lock_path_is_machine_wide():
    path = runner.default_lock_path()
    assert "AppData" not in str(path)


@pytest.mark.parametrize("variants", [[0], [-2], ["bogus"]])
def test_invalid_variants_are_rejected(variants):
    from digitalmodel.solvers.benchmark.cases import resolve_variants

    with pytest.raises(ValueError):
        resolve_variants(variants, cores=8)


@pytest.mark.parametrize("kw", [{"repeats": 0}, {"warmup": -1}])
def test_invalid_repeat_counts_are_rejected(tmp_path, kw):
    with pytest.raises(ValueError):
        _run([_case("fake", [])], tmp_path, **kw)


# ---------------------------------------------------- MPI ranks vs threads (#2320)


def _echo_case(variants, cores_kind):
    def run(work_dir, variant):
        return {"ok": True, "wall_s": 2, "solve_s": 1, "fingerprint": {"x": 1.0},
                "threads_observed": variant}

    return runner.Case("fake", "fake", variants, run, lambda: "1",
                       cores_kind=cores_kind)


def test_all_resolves_to_physical_cores_for_mpi_rank_cases(tmp_path):
    # Open MPI's default slot count is physical cores: 32 ranks on a
    # 16-core/32-thread host is refused, so "all" must mean 16 there.
    receipt = _run([_echo_case([8, "all"], "physical")], tmp_path, repeats=1,
                   cores=32, physical_cores=16)
    assert [r["variant"] for r in receipt["results"]] == [8, 16]


def test_all_stays_logical_for_thread_cases(tmp_path):
    receipt = _run([_echo_case([1, "all"], "logical")], tmp_path, repeats=1,
                   cores=32, physical_cores=16)
    assert [r["variant"] for r in receipt["results"]] == [1, 32]


def test_unknown_physical_core_count_falls_back_to_logical(tmp_path, monkeypatch):
    monkeypatch.setattr(env, "_physical_cores", lambda: None)
    receipt = _run([_echo_case(["all"], "physical")], tmp_path, repeats=1, cores=12)
    assert [r["variant"] for r in receipt["results"]] == [12]


def test_openfoam_case_counts_physical_cores():
    from digitalmodel.solvers.benchmark.solvers import CASES

    assert CASES["openfoam"]().cores_kind == "physical"
    assert CASES["orcawave"]().cores_kind == "logical"


def _writing_case(outcomes):
    """A fake case that leaves a partial output in its work folder."""
    queue = list(outcomes)

    def run(work_dir, variant):
        (work_dir / "partial.log").write_text("solver output")
        outcome = queue.pop(0)
        if isinstance(outcome, Exception):
            raise outcome
        return outcome

    return runner.Case(name="fake", solver="fake", variants=[1], run=run,
                       version=lambda: "1.0", rel_tol=1e-6, abs_tol=0.0)


def test_failed_repeat_work_is_retained_and_successful_work_cleaned(tmp_path):
    # Issue #2124: failure must not delete the attempt's inputs and partial output.
    case = _writing_case([_ok(10, 1.0), {"ok": False, "error": "licence"},
                          RuntimeError("no solver")])
    entry = _run([case], tmp_path, repeats=3)["results"][0]
    assert entry["retained_failed_work"] == ["fake-1-1", "fake-1-2"]
    assert not (tmp_path / "fake-1-0").exists()
    for name in entry["retained_failed_work"]:
        assert (tmp_path / name / "partial.log").read_text() == "solver output"
    assert entry["errors"][0] == "licence"
    assert entry["complete"] is False


def test_successful_pack_retains_no_work(tmp_path):
    entry = _run([_writing_case([_ok(10, 1.0)])], tmp_path, repeats=1)["results"][0]
    assert entry["retained_failed_work"] == []
    assert not (tmp_path / "fake-1-0").exists()


def test_retry_in_shared_root_keeps_earlier_failure(tmp_path):
    # Review round 2, point 2: a second run in the same work root used to
    # reuse fake-1-0 and delete the first run's failure evidence on success.
    first = _run([_writing_case([{"ok": False, "error": "licence"}])], tmp_path,
                 repeats=1)["results"][0]
    assert first["retained_failed_work"] == ["fake-1-0"]
    second = _run([_writing_case([_ok(10, 1.0)])], tmp_path, repeats=1)["results"][0]
    assert second["retained_failed_work"] == []
    assert (tmp_path / "fake-1-0" / "partial.log").read_text() == "solver output"
    assert not (tmp_path / "fake-1-0.2").exists()  # the retry cleaned only its own


def test_failed_retry_in_shared_root_gets_its_own_folder(tmp_path):
    for _ in range(2):
        _run([_writing_case([{"ok": False, "error": "licence"}])], tmp_path, repeats=1)
    assert sorted(p.name for p in tmp_path.iterdir()) == ["fake-1-0", "fake-1-0.2"]


def _load_cli():
    import importlib.util
    from pathlib import Path

    path = Path(__file__).resolve().parents[3] / "scripts" / "solver_benchmark.py"
    spec = importlib.util.spec_from_file_location("solver_benchmark_cli", path)
    script = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(script)
    return script


@pytest.mark.parametrize("outcome", [{"ok": False, "error": "licence"}, None])
def test_cli_default_temp_root_keeps_failed_evidence_only(tmp_path, monkeypatch,
                                                          capsys, outcome):
    # Review round 2, point 1: without --work-dir or --keep the CLI removed the
    # whole temporary root, including the failed folder the receipt names.
    import functools
    import tempfile

    script = _load_cli()
    scratch = tmp_path / "scratch"
    monkeypatch.setattr(tempfile, "mkdtemp", lambda **_: str(scratch))
    monkeypatch.setattr(runner, "default_lock_path", lambda: tmp_path / "bench.lock")
    monkeypatch.setattr(runner, "run_pack",
                        functools.partial(runner.run_pack, load_sampler=IDLE))
    monkeypatch.setitem(script.CASES, "fake",
                        lambda: _writing_case([outcome or _ok(10, 1.0)]))
    code = script.main(["run", "--machine-label", "m1", "--solvers", "fake",
                        "--repeats", "1", "--warmup", "0",
                        "--out", str(tmp_path / "receipts")])
    receipt = json.loads(next((tmp_path / "receipts" / "m1").glob("*.json")).read_text())
    retained = receipt["results"][0]["retained_failed_work"]
    out = capsys.readouterr().out
    if outcome:
        assert code == 1 and retained == ["fake-1-0"]
        assert (scratch / "fake-1-0" / "partial.log").read_text() == "solver output"
        assert f"failed work retained in {scratch}: fake-1-0" in out
        assert str(scratch) not in json.dumps(receipt)
    else:
        assert code == 0 and retained == []
        assert not scratch.exists()
        assert "failed work retained" not in out


def test_missing_version_cannot_excuse_doubled_drag():
    base = _receipt([_entry("drag", 2, {"cd": .42}, sv="v2312")])
    new = _receipt([_entry("drag", 2, {"cd": .84}, sv=None)])
    assert not compare.compare(new, base)["ok"]


@pytest.mark.parametrize("bad", [True, math.inf, None, -1, math.nan])
@pytest.mark.parametrize("key", ["rel_tol", "abs_tol"])
def test_invalid_tolerance(key, bad):
    entry = _entry("drag", 2, {"cd": .42})
    with pytest.raises(ValueError, match=key):
        compare.compare(_receipt([{**entry, key: bad, "fingerprint": {"cd": .84}}]),
                        _receipt([entry]))


@pytest.mark.parametrize("bad", [{"n_ok": 0}, {"n_ok": True}, {"n_ok": 2},
                                 {"complete": False}, {"fingerprint_consistent": False}])
def test_ineligible_evidence_despite_flag(bad):
    entry = _entry("drag", 2, {"cd": .42}, n_ok=3)
    base = dict(_receipt([{**entry, **bad}]), repeats=3)
    assert not compare.compare(_receipt([entry]), base)["ok"]


@pytest.mark.parametrize("bad", [[], True])
def test_empty_or_logical_fingerprint(tmp_path, bad):
    receipt = _run([_case("drag", [_ok(3, bad)])], tmp_path, repeats=1)
    assert not receipt["ok"] and not receipt["results"][0]["baseline_eligible"]


def test_float_core_count_still_checks_proof(tmp_path):
    case = _case("drag", [_ok(3, .42)])
    case.variants = ["all"]
    receipt = _run([case], tmp_path, repeats=1, cores=4.0)
    assert not receipt["ok"] and not receipt["results"][0]["baseline_eligible"]


def test_linux_guest_ticks_already_in_user(monkeypatch):
    # Linux /proc/stat includes guest in user and guest_nice in nice.
    monkeypatch.setattr(env.Path, "read_text", lambda _: "cpu0 8 0 0 92 0 0 0 0 8 0")
    assert env._proc_stat() == [(100, 92)]


@pytest.mark.parametrize("mesh,iteration,reason", [
    ("Failed 1 mesh checks.", 100, "mesh"),
    ("Mesh OK.", 90, "iteration"),
])
def test_openfoam_requires_valid_mesh_and_current_drag(tmp_path, monkeypatch, mesh, iteration, reason):
    from types import SimpleNamespace
    from digitalmodel.solvers.benchmark import solvers

    foam = SimpleNamespace(root=tmp_path, environment=dict, version="test", metadata={})
    monkeypatch.setattr(solvers, "resolve_openfoam", lambda: foam)
    tutorial = tmp_path / "tutorials" / solvers.cases.OPENFOAM_TUTORIAL
    for directory in ("0.orig", "constant/polyMesh", "postProcessing/forceCoeffs/0"):
        (tutorial / directory).mkdir(parents=True)
    (tutorial / "postProcessing/forceCoeffs/0/coefficient.dat").touch()
    geometry = tmp_path / "tutorials/resources/geometry"
    geometry.mkdir(parents=True)
    (geometry / "motorBike.obj.gz").touch()
    monkeypatch.setattr(solvers.cases, "prepare_openfoam_case", lambda *_: None)
    monkeypatch.setattr(solvers.cases, "parse_force_coeffs",
                        lambda _: {"iterations": iteration, "cd": .423})

    def run(case, env, command, log, **kwargs):
        if log == "checkMesh":
            return "cells: 100\n" + mesh
        if log == "simpleFoam":
            return "nProcs : 8\nTime = 100\nEnd"
        return ""

    monkeypatch.setattr(solvers, "_foam", run)
    with pytest.raises(ValueError, match=reason):
        solvers.run_openfoam(tmp_path / "work", 8)


# ------------------------------------------------- code-review r3 finding 3


def _sentinel_version(monkeypatch):
    """The version the MAPDL probe returns for an install under vLatest."""
    from digitalmodel.solvers.benchmark import solvers

    monkeypatch.setattr(solvers, "mapdl_executable",
                        lambda: "/ansys_inc/vLatest/ansys/bin/mapdl")
    return solvers.mapdl_version()


@pytest.mark.parametrize("pair", [("v261", "SENTINEL"), ("SENTINEL", "v261"),
                                  ("SENTINEL", "SENTINEL"), ("v261", " Unknown ")])
def test_unknown_version_sentinel_does_not_waive_a_mismatch(pair, monkeypatch):
    sentinel = _sentinel_version(monkeypatch)
    assert sentinel == compare.UNKNOWN_VERSION
    new_v, base_v = (sentinel if v == "SENTINEL" else v for v in pair)
    base = _receipt([_entry("a", 10, {"x": 0.42}, sv=base_v)])
    new = _receipt([_entry("a", 10, {"x": 0.84}, sv=new_v)])
    result = compare.compare(new, base)
    assert result["rows"][0]["fingerprint"] == "MISMATCH"
    assert result["ok"] is False
    assert not compare.version_recorded(sentinel)
