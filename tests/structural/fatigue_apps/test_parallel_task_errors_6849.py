"""A task error on the parallel path fails the run instead of dropping rows (#6849)."""

import pytest

from digitalmodel.structural.fatigue_apps.parallel_processor import (
    ParallelFatigueProcessor,
)
from digitalmodel.structural.fatigue_apps.reference_seastate_processor import (
    FatigueCondition,
    FatigueResult,
)


def _condition(cid):
    return FatigueCondition(
        id=cid, wind_speed=5.0, wind_dir=0.0, hs=0.5, tp=3.0, wave_dir=0.0,
        occurrence=10.0,
    )


def _result(config, strut, cid):
    return FatigueResult(
        config=config, strut=strut, condition_id=cid, tension_ranges=1,
        max_tension=1.0, min_tension=0.0, mean_tension=0.5, max_stress_range=1.0,
        damage=1e-6, weighted_damage=1e-7, annual_damage=1e-7,
        fatigue_life_years=1e7, occurrence_pct=10.0,
    )


class _Stub:
    """Base processor whose condition 2 raises the given error."""

    def __init__(self, error=None, none_for=()):
        self.error = error
        self.none_for = set(none_for)

    def process_fatigue_condition(self, config_name, condition, strut_num):
        if self.error is not None and condition.id == 2:
            raise self.error
        if condition.id in self.none_for:
            return None
        return _result(config_name, strut_num, condition.id)


def _run(stub, n_conditions=3):
    proc = ParallelFatigueProcessor(stub, num_workers=2, use_threading=True,
                                    show_progress=False)
    tasks = proc.create_tasks(["cfg"], [1, 2], [_condition(i) for i in range(1, n_conditions + 1)])
    return proc, proc.process_batch_parallel(tasks)


@pytest.mark.parametrize(
    "error",
    [
        ValueError("tension range 9e9 outside the tension-stress table"),
        TypeError("bad type"),
        FileNotFoundError("missing time trace"),
    ],
)
def test_domain_error_fails_the_run_with_the_same_type(error):
    proc = ParallelFatigueProcessor(_Stub(error), num_workers=2, use_threading=True,
                                    show_progress=False)
    tasks = proc.create_tasks(["cfg"], [1, 2], [_condition(i) for i in (1, 2, 3)])
    with pytest.raises(type(error), match="cfg_S[12]_FC002"):
        proc.process_batch_parallel(tasks)
    # Both failed tasks are recorded, so the summary can name them.
    assert sorted(t.task_id for t in proc.failed_tasks) == ["cfg_S1_FC002", "cfg_S2_FC002"]


def test_process_single_task_does_not_swallow_domain_error():
    proc = ParallelFatigueProcessor(_Stub(ValueError("out of table")), num_workers=1,
                                    use_threading=True, show_progress=False)
    task = proc.create_tasks(["cfg"], [1], [_condition(2)])[0]
    with pytest.raises(ValueError, match="out of table"):
        proc.process_single_task(task)


def test_clean_run_returns_every_row():
    proc, results = _run(_Stub())
    assert len(results) == 6
    assert proc.failed_tasks == []
    assert proc.get_performance_metrics()["failed_tasks"] == 0


def test_no_result_is_counted_as_failed_not_raised():
    # A task with no data (None) keeps the old behaviour: counted, not raised.
    proc, results = _run(_Stub(none_for={3}))
    assert len(results) == 4
    assert sorted(t.task_id for t in proc.failed_tasks) == ["cfg_S1_FC003", "cfg_S2_FC003"]
    assert proc.get_performance_metrics()["failed_tasks"] == 2



@pytest.mark.parametrize("group", ["process_by_configuration", "process_by_strut"])
def test_grouping_keeps_all_missing_cases(group):
    class Partial:
        def process_fatigue_condition(self, config_name, condition, strut_num):
            if config_name == "B" and strut_num == 2:
                return _result(config_name, strut_num, condition.id)

    proc = ParallelFatigueProcessor(Partial(), 1, use_threading=True, show_progress=False)
    getattr(proc, group)(["A", "B"], [1, 2], [_condition(1)])
    # Two configurations times two struts, only B2 has data.
    assert {task.task_id for task in proc.failed_tasks} == {
        "A_S1_FC001", "A_S2_FC001", "B_S1_FC001",
    }
    assert proc.get_performance_metrics()["total_tasks"] == 4
    assert proc.get_performance_metrics()["failed_tasks"] == 3


def test_audit597_every_task_missing():
    proc, results = _run(_Stub(none_for={1, 2, 3}))
    assert results == []
    metrics = proc.get_performance_metrics()
    # 2 struts x 3 conditions, none with a usable history.
    assert metrics["total_tasks"] == metrics["failed_tasks"] == 6
    assert metrics["successful_tasks"] == 0
