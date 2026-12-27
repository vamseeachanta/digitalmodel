"""Adapt the runner interfaces to invoke(runner, **thread_options)."""

import pytest


@pytest.fixture
def single_model(tmp_path, monkeypatch):
    from digitalmodel.solvers.orcaflex import run_to_sim

    monkeypatch.setattr(run_to_sim, "ORCAFLEX_AVAILABLE", True)
    path = tmp_path / "case.yml"
    path.write_text("General: {}\n", encoding="utf-8")
    return lambda runner, **options: runner(**options).run_single_model(path)


@pytest.fixture
def worker(tmp_path, monkeypatch):
    from digitalmodel.solvers.orcaflex import orcaflex_optimized_parallel_v2 as parallel

    monkeypatch.setattr(parallel, "ORCAFLEX_AVAILABLE", True)
    path = tmp_path / "case.dat"
    path.write_text("General: {}\n", encoding="utf-8")
    return lambda runner, **options: runner(
        {"file_path": str(path), "config": {"output_dir": str(tmp_path)}, **options}
    )
