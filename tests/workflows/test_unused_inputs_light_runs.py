"""Light trial runs of the unused-inputs sweep (#6619).

The nightly sweep timed out on ``platform-screen``: each engine run spends most
of its time in the built-in sensitivity pass. The sweep now runs that
workflow's trials without the pass, and runs again in full every trial whose
light result equals the light baseline, so each reported effect is the one a
full run gives.
"""

from __future__ import annotations

import importlib.util
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
BASE = "b" * 64
LIGHT_BASE = "l" * 64


@pytest.fixture(scope="module")
def sweep():
    spec = importlib.util.spec_from_file_location(
        "unused_inputs_light", ROOT / "scripts/audits/unused_inputs.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _fake_runs(sweep, monkeypatch, light_results, full_results):
    """Replace the forked runs: baselines, then the listed trial results in order."""
    calls = []

    def fake(seconds, row, cfgs, workers=1, light=False):
        calls.append((light, len(cfgs)))
        if len(calls) <= 2:  # full baseline pair, then light baseline pair
            return [(LIGHT_BASE if light else BASE, [])] * len(cfgs)
        source = light_results if light else full_results
        return [(source.pop(0), []) for _ in cfgs]

    monkeypatch.setattr(sweep, "isolated_all", fake)
    return calls


def test_platform_screen_trials_run_light_and_unchanged_ones_again_in_full(sweep, monkeypatch):
    row = {"id": "platform-screen"}
    cfg = {"basename": "platform_screen", "platform_screen": {"a": 1.0, "b": 2, "c": True}}
    monkeypatch.setattr(sweep, "trials", lambda _cfg: [
        ("zz_misspelled_key", "added", {}), ("platform_screen.a", "changed", {}),
        ("platform_screen.b", "changed", {}), ("platform_screen.c", "changed", {}),
    ])
    from digitalmodel.workflow_api import runner
    monkeypatch.setattr(runner, "build_cfg", lambda _row, _x: cfg)
    # light: refused, changed, same as the light baseline twice
    calls = _fake_runs(sweep, monkeypatch, ["ValueError", "x" * 64, LIGHT_BASE, LIGHT_BASE],
                       ["y" * 64, BASE])
    rows = sweep.audit((row, 60.0, 2))
    assert calls == [(False, 2), (True, 2), (True, 4), (False, 2)]
    assert [r[4] for r in rows] == ["refused (ValueError)", "changed the result",
                                    "changed the result", "no effect"]


def test_other_workflows_still_run_every_trial_in_full(sweep, monkeypatch):
    cfg = {"basename": "x", "x": {"a": 1.0}}
    from digitalmodel.workflow_api import runner
    monkeypatch.setattr(runner, "build_cfg", lambda _row, _x: cfg)
    monkeypatch.setattr(sweep, "trials", lambda _cfg: [("x.a", "changed", {})])
    calls = _fake_runs(sweep, monkeypatch, [], [BASE])
    rows = sweep.audit(({"id": "not-light"}, 60.0))
    assert calls == [(False, 2), (False, 1)]
    assert rows[0][4] == "no effect"


def test_unreproducible_light_baseline_is_reported_not_run(sweep, monkeypatch):
    cfg = {"basename": "platform_screen", "platform_screen": {"a": 1.0}}
    from digitalmodel.workflow_api import runner
    monkeypatch.setattr(runner, "build_cfg", lambda _row, _x: cfg)
    answers = iter([[(BASE, [])] * 2, [(LIGHT_BASE, []), ("m" * 64, [])]])
    monkeypatch.setattr(sweep, "isolated_all", lambda *a, **k: next(answers))
    rows = sweep.audit(({"id": "platform-screen"}, 60.0))
    assert rows == [("platform-screen", 1, "", "baseline", "light baseline not reproducible", "not run")]


def test_light_platform_screen_result_is_the_full_result_without_sensitivity(sweep, monkeypatch):
    """The premise of the light run: it drops the sensitivity pass and nothing else."""
    import yaml

    from digitalmodel.naval_architecture import platform_screen as module

    monkeypatch.setattr(module, "platform_screen", module.platform_screen)
    full_function = module.platform_screen
    settings = yaml.safe_load(
        (ROOT / "examples/workflows/platform-screen/input.yml").read_text(encoding="utf-8")
    )["platform_screen"]
    settings = {k: v for k, v in settings.items() if k not in ("case", "outputs")}
    full = full_function(settings)
    sweep.LIGHT["platform-screen"]()
    light = module.platform_screen(settings)
    assert "sensitivity" in full and "sensitivity" not in light
    assert light == {k: v for k, v in full.items() if k != "sensitivity"}


@pytest.mark.parametrize("cpus, expected", [
    (4, 2),  # the 4-CPU runner: two runs overlap (#6619: 611 s one at a time, 303 s two)
    (1, 1), (2, 1), (3, 1), (32, 16), (None, 1), (0, 1),
])
def test_runs_at_a_time_lets_two_overlap_on_a_four_cpu_runner(sweep, cpus, expected):
    assert sweep.runs_at_a_time(cpus) == expected


def test_runs_at_a_time_takes_numpy_integers(sweep):
    np = pytest.importorskip("numpy")
    assert sweep.runs_at_a_time(np.int32(4)) == 2
    assert type(sweep.runs_at_a_time(np.int64(8))) is int


@pytest.mark.parametrize("cpus", [True, False, 4.0, float("nan"), "4", -1])
def test_runs_at_a_time_refuses_what_is_not_a_processor_count(sweep, cpus):
    with pytest.raises((TypeError, ValueError)):
        sweep.runs_at_a_time(cpus)


@pytest.mark.parametrize("name", ["True_", "False_", "bool_array"])
def test_runs_at_a_time_refuses_numpy_booleans(sweep, name):
    # np.bool_ is not a bool subclass, and operator.index(np.True_) gives 1
    # with only a DeprecationWarning under numpy<2 (#6698 after-merge read).
    np = pytest.importorskip("numpy")
    cpus = np.array(True) if name == "bool_array" else getattr(np, name)
    with pytest.raises(TypeError):
        sweep.runs_at_a_time(cpus)


def test_runs_at_a_time_refuses_numpy_nan_and_odd_integers(sweep):
    np = pytest.importorskip("numpy")
    with pytest.raises(TypeError):
        sweep.runs_at_a_time(np.float64("nan"))
    with pytest.raises(ValueError):
        sweep.runs_at_a_time(np.int64(-1))
    assert sweep.runs_at_a_time(np.uint8(255)) == 127  # 255 // 2
    assert sweep.runs_at_a_time(np.array(4)) == 2  # 0-d integer array
