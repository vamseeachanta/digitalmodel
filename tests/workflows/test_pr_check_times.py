"""Timing arithmetic and API traversal, independent of live GitHub state."""

from copy import deepcopy
from scripts.ci import pr_check_times as timing


def stamp(seconds):
    return f"2026-12-21T00:{seconds // 60:02d}:{seconds % 60:02d}Z"


def job(name, created, start, end, conclusion="success"):
    return dict(name=name, created_at=stamp(created), started_at=stamp(start),
                completed_at=stamp(end), conclusion=conclusion, steps=[])


def sample():
    return dict(measured_at=stamp(200), required=["Gate"], runs=[dict(
        id=1, name="Tests", created_at=stamp(0), run_started_at=stamp(0),
        run_attempt=1, conclusion="success", jobs=[
            job("one", 0, 5, 50), job("two", 0, 10, 80),
            job("Gate", 80, 90, 95), job("unused", 0, 0, 0, "skipped")])])


def test_parallel_runtime_includes_dependent_wait_without_summing_branches():
    report = timing.render(sample())
    assert "| Tests | 1 | 5.0 | 5.0 | 90.0 | 90.0 |" in report
    assert "| Tests / Gate | 1 | 10.0 | 10.0 | 5.0 | 5.0 |" in report
    assert "| Tests / Gate | 1 | 95.0 | 95.0 |" in report
    assert '"Tests / unused": 1' in report


def test_rerun_excludes_time_between_attempts():
    data = sample()
    data["runs"][0].update(run_attempt=2, created_at="2026-12-20T00:00:00Z")
    assert "| Tests / Gate | 1 | 95.0 | 95.0 |" in timing.render(data)


def test_nearest_rank_p90_and_even_median():
    assert timing.stats([100, *range(1, 10)]) == (5.5, 9)


def test_split_sensitivity_keeps_the_parallel_max_and_aggregate_lag():
    data = sample()
    jobs = data["runs"][0]["jobs"]
    for i, runner in enumerate(jobs[:2], 1):
        runner["name"] = f"PR tests (runner {i})"
        runner["steps"] = [dict(name="Run the selected tests", conclusion="success",
                                started_at=stamp(10), completed_at=stamp(30))]
    jobs[2]["name"] = "Domain test aggregate"
    estimates, steps = timing.split_scenario(data["runs"])
    assert estimates == [85]  # max(50-10, 80-10) + (95-80)
    assert steps["Run the selected tests"] == [20]


def test_collection_pages_jobs_and_resolves_missing_pr_associations(monkeypatch):
    run = dict(sample()["runs"][0], updated_at=stamp(100), head_sha="abc",
               status="completed", pull_requests=[])
    calls = []

    def api(endpoint):
        calls.append(endpoint)
        if "rules/branches" in endpoint:
            return [{"type": "required_status_checks", "parameters": {
                "required_status_checks": [{"context": "Gate"}]}}]
        if "/commits/" in endpoint:
            return [{"base": {"ref": "main"}}]
        if "/jobs?" in endpoint:
            page = int(endpoint.rsplit("=", 1)[1])
            return {"total_count": 2, "jobs": [job(str(page), 0, 1, 2)]}
        return {"workflow_runs": [deepcopy(run)]}

    monkeypatch.setattr(timing, "api", api)
    data = timing.collect("example/repository", 1)
    assert len(data["runs"][0]["jobs"]) == 2
    assert any("/attempts/1/jobs?" in call and "page=2" in call for call in calls)
    assert any("created=%3C%3D" in call for call in calls)
