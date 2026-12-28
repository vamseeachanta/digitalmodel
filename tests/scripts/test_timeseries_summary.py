"""CLI checks for numeric CSV time histories."""

import importlib.util
import json
import math
import shlex
import subprocess
import sys
from collections import Counter
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reusable/timeseries_summary.py"


def load_script():
    spec = importlib.util.spec_from_file_location("timeseries_summary", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def run(*args, error=None):
    result = subprocess.run(
        [sys.executable, SCRIPT, *args],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=30,
    )
    if error:
        assert result.returncode != 0
        assert error in result.stderr
        assert "Traceback" not in result.stderr
        assert result.stdout == ""
    else:
        assert result.returncode == 0, result.stderr
    return result.stdout


def history(path, values):
    path.write_text("time,x\n" + "".join(f"{i},{x}\n" for i, x in enumerate(values)))
    return path


def test_statistics_mpm_envelope_and_repeat(tmp_path):
    # Hand check: deviations +/-2 with two upward crossings of 10.
    a = history(tmp_path / "a.csv", [8, 12, 8, 12])
    b = history(tmp_path / "b.csv", [-13, -13, -13])
    first = run(a, b)
    assert run(a, b) == run(b, a) == first
    assert run("--dry", a, b) == ""
    assert sorted(tmp_path.iterdir()) == [a, b]
    doc = json.loads(first)
    channel = doc["cases"]["a.csv"]["channels"]["x"]
    assert (channel["mean"], channel["std"]) == (10, 2)
    assert channel["min_time"] == 0
    assert channel["max_time"] == 1
    assert "Rayleigh" in doc["methods"]["mpm"]
    assert channel["mpm"]["mean_upcrossings"] == 2
    # Mode of the larger of two Rayleigh peaks, found independently by
    # maximizing 2 F f with SciPy's bounded scalar search: x = 1.457016, so
    # 10 + 2 x = 12.914033. The large-N form 10 + 2 sqrt(2 ln 2) = 12.354820
    # is 4.33 % lower and is not used.
    assert channel["mpm"]["value"] == pytest.approx(12.914033, abs=1e-6)
    flat = doc["cases"]["b.csv"]["channels"]["x"]
    assert flat["rainflow"] == []
    assert flat["std"] == 0
    assert "value" not in flat["mpm"]
    assert "not established" in flat["mpm"]["reason"]
    assert doc["envelope"]["x"] == {
        "min": {"value": -13, "time": 0, "case": "b.csv"},
        "max": {"value": 12, "time": 1, "case": "a.csv"},
        "governing_case": "b.csv",
    }


@pytest.mark.parametrize(
    ("n", "mode"),
    [
        # Independent bounded maximization of n F^(n-1) f, F = 1 - exp(-x^2/2).
        (2, 1.4570163),
        (14, 2.3754504),
        (15, 2.4027659),
        (36, 2.7290876),
        (1000, 3.7368409),
    ],
)
def test_rayleigh_mpm_factor_finite_sample(n, mode):
    tool = load_script()
    assert tool.rayleigh_mpm_factor(n) == pytest.approx(mode, abs=1e-6)
    assert tool.rayleigh_mpm_factor(np.int32(n)) == tool.rayleigh_mpm_factor(n)
    # Exceeds the large-N limit, which converges from below.
    assert tool.rayleigh_mpm_factor(n) > math.sqrt(2 * math.log(n))


@pytest.mark.parametrize(
    "bad",
    [
        True,
        np.bool_(True),
        1,
        0,
        -3,
        2.5,
        math.nan,
        math.inf,
        None,
        np.timedelta64(2),
        np.datetime64("2020-01-01"),
        2 + 0j,
        "2",
        np.ma.masked,
        10**400,
    ],
)
def test_rayleigh_mpm_factor_refuses_outside_domain(bad):
    with pytest.raises((TypeError, ValueError)):
        load_script().rayleigh_mpm_factor(bad)


@pytest.mark.parametrize(
    "values",
    [[1, math.nan, 2], [True, False, True], [None, 1, 2], [1, 2]],
)
def test_summarize_refuses_outside_domain(values):
    with pytest.raises((TypeError, ValueError)):
        load_script().summarize([0, 1, 2], values)


def test_astm_e1049_85_figure_6(tmp_path):
    # ASTM E1049-85 section 5.4.4, worked history and range counts.
    path = history(tmp_path / "cycles.csv", [-2, 1, -3, 5, -1, 3, -4, 4, -2])
    channel = json.loads(run(path))["cases"][path.name]["channels"]["x"]
    counts = Counter()
    for cycle in channel["rainflow"]:
        counts[cycle["range"]] += cycle["count"]
    assert counts == {3: 0.5, 4: 1.5, 6: 0.5, 8: 1, 9: 0.5}
    assert channel["rainflow_count"] == 4


def test_startup_and_spike_are_reported_without_silent_trimming(tmp_path):
    path = history(tmp_path / "screen.csv", [100, 90] + [0] * 8 + [30] + [0] * 9)
    full = json.loads(run(path))["cases"][path.name]
    assert full["channels"]["x"]["max"] == 100
    trimmed = json.loads(run("--start", "2", path))["cases"][path.name]
    assert (trimmed["excluded"], trimmed["samples"]) == (2, 18)
    assert trimmed["channels"]["x"]["max"] == 30
    assert trimmed["channels"]["x"]["quality"] == {
        "startup_transient_times": [0, 1],
        "spike_times": [10],
    }


@pytest.mark.parametrize(
    ("csv", "message"),
    [
        ("", "header"),
        ("time,x,x\n", "unique"),
        ("t,x\n", "missing column"),
        ("time,x\n0,1\n1,2\n", "three samples"),
        ("time,x\n0,1\n1,\n2,3\n", "finite"),
        ("time,x\n0,1\n1,NaN\n2,3\n", "finite"),
        ("time,x\n0,1\n1,inf\n2,3\n", "finite"),
        ("time,x\n0,1\n1,2,3\n2,4\n", "field count"),
        ("time,x\n0,1\n1,2\n1,3\n", "increase strictly"),
        ("time,x\n0,1\n1,2\n3,3\n", "gap"),
        ("time,y\n0,1\n1,2\n2,3\n", "inconsistent channels"),
    ],
)
def test_reject_whole_batch(tmp_path, csv, message):
    valid = history(tmp_path / "a.csv", [1, 2, 3])
    bad = tmp_path / "b.csv"
    bad.write_text(csv)
    run(valid, bad, error=message)


def test_refuse_unsafe_options_and_files(tmp_path):
    path = history(tmp_path / "data.csv", [1, 2, 3])
    run(tmp_path / "missing.csv", error="missing")
    run(path, path, error="duplicate")
    run("--dry", "--step", "0.5", path, error="gap")
    run("--start", "NaN", path, error="finite")
    run("--column", "time", path, error="separate")


def test_repository_cylinder_example():
    example = json.loads(SCRIPT.with_suffix(".json").read_text())["example"]
    assert example in run("--help")
    doc = json.loads(run(*shlex.split(example)[2:]))
    # Fine grid, first CSV data row. The initial lift governs even though flagged.
    assert doc["envelope"]["Cl"]["min"] == {
        "case": "history_fine.csv",
        "value": -11.98955,
        "time": 0,
    }
    fine = doc["cases"]["history_fine.csv"]["channels"]
    assert set(fine) == {"Cl"}
    assert 0 in fine["Cl"]["quality"]["startup_transient_times"]


def test_repository_fatigue_history():
    path = "examples/domains/input_files/fatigue_analysis/stress_time_series.csv"
    doc = json.loads(run(path))
    # Direct readings from the stress history at t = 2.75 and t = 3.
    assert doc["envelope"]["stress_range"]["min"]["value"] == 29.1
    assert doc["envelope"]["mean_stress"]["max"]["value"] == 31.8
