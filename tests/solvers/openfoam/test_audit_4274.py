"""Offline regressions for audit items 43, 44 and 45."""

import math
import re
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.case_builder import OpenFOAMCaseBuilder
from digitalmodel.solvers.openfoam.marine_solvers import VIVSetup
from digitalmodel.solvers.openfoam.spectral_analysis import extract_natural_frequency
from digitalmodel.solvers.openfoam.validation.cylinder import (
    CylinderConfig,
    build_cylinder_case,
)
from .validation import test_cylinder as cylinder_tests


@pytest.mark.parametrize("nu", [1e-6, 2.5e-5])
def test_emitted_reynolds_matches_target(tmp_path, nu):
    cfg = CylinderConfig(reynolds=100, diameter=0.1, nu=nu)
    case = build_cylinder_case(cfg, tmp_path)
    field = (case / "0/U").read_text()
    inlet = re.search(r"inlet\s*\{([^}]+)\}", field)[1]
    velocity = float(re.search(r"value\s+uniform\s+\((\S+)\s+0\s+0\)", inlet)[1])
    transport = (case / "constant/transportProperties").read_text()
    emitted_nu = float(re.search(r"^nu\s+([^;]+);", transport, re.M)[1])
    # Independent rearrangement of Re = U D / nu, cylinder.py free_stream_velocity.
    assert velocity == pytest.approx(100 * nu / 0.1)
    assert emitted_nu == pytest.approx(nu)
    assert velocity * 0.1 / emitted_nu == pytest.approx(100)


@pytest.mark.parametrize("argument", ["reynolds", "diameter", "nu"])
@pytest.mark.parametrize("bad", [0, -1, math.nan, math.inf, -math.inf])
def test_cylinder_rejects_invalid_physics(tmp_path, argument, bad):
    cfg = CylinderConfig(**{argument: bad})
    with pytest.raises(ValueError, match=argument):
        build_cylinder_case(cfg, tmp_path)
    assert not list(tmp_path.iterdir())


def test_cylinder_rejects_mutated_config(tmp_path):
    cfg = CylinderConfig()
    cfg.nu = math.nan
    with pytest.raises(ValueError, match="nu"):
        build_cylinder_case(cfg, tmp_path)


@pytest.mark.parametrize("speed", [0.0, -0.25, 0.25])
def test_viv_emits_signed_current_speed(tmp_path, speed):
    case = OpenFOAMCaseBuilder(VIVSetup(current_speed=speed).case).build(tmp_path)
    field = (case / "0/U").read_text()
    inlet = re.search(r"inlet\s*\{([^}]+)\}", field)[1]
    assert float(re.search(r"uniform\s+\((\S+)", inlet)[1]) == speed


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_viv_rejects_nonfinite_speed(bad):
    with pytest.raises(ValueError, match="current_speed"):
        VIVSetup(current_speed=bad)


@pytest.mark.parametrize("output", ["absent", "empty", "unrelated"])
def test_completed_run_requires_measurements(tmp_path, monkeypatch, output):
    monkeypatch.setattr(cylinder_tests, "solver_capable", lambda path: True)

    def completed(runner, case):
        pp = case / "postProcessing"
        if output != "absent":
            pp.mkdir()
        if output == "unrelated":
            (pp / "other.dat").write_text("0 0\n")
        return SimpleNamespace(
            status=cylinder_tests.OpenFOAMRunStatus.COMPLETED, error_message=""
        )

    monkeypatch.setattr(cylinder_tests.OpenFOAMRunner, "run", completed)
    # Exercise the actual solve assertion. A skip cannot count as a pass.
    with pytest.raises(AssertionError, match="postProcessing|force"):
        try:
            cylinder_tests.test_cylinder_solve_matches_references(tmp_path)
        except pytest.skip.Exception:
            pytest.fail("completed run skipped missing measurements")


@pytest.mark.parametrize("method", ["fft", "welch"])
@pytest.mark.parametrize("level", [0.0, 2.0, -2.0, 0.1])
def test_steady_lift_has_no_shedding_peak(method, level):
    result = extract_natural_frequency(
        np.full(64, level), sample_rate=0.10496, min_frequency=1e-6, method=method
    )
    # For constant L, L - mean(L) = 0 and every non-DC Fourier coefficient is 0.
    assert np.all(result.spectrum == 0)
    assert result.peaks == []
    assert math.isnan(result.dominant_frequency)
    assert math.isnan(result.dominant_period)


@pytest.mark.parametrize("method", ["fft", "welch"])
def test_lift_tone_recovers_independent_frequency(method):
    count, fs, cycles = 64, 0.10496, 5
    lift = np.sin(2 * np.pi * cycles * np.arange(count) / count)
    result = extract_natural_frequency(
        lift, sample_rate=fs, method=method, min_frequency=1e-6
    )
    assert result.dominant_frequency == pytest.approx(cycles * fs / count)
    assert result.peaks[0].amplitude > 0


@pytest.mark.parametrize(
    "argument,bad",
    [
        ("signal", []),
        ("signal", [1]),
        ("signal", [0, math.nan, 1]),
        ("signal", [0, math.inf, 1]),
        ("signal", [0, -math.inf, 1]),
        ("sample_rate", 0),
        ("sample_rate", -1),
        ("sample_rate", math.nan),
        ("sample_rate", math.inf),
        ("sample_rate", -math.inf),
        ("min_frequency", -1),
        ("min_frequency", math.nan),
        ("min_frequency", math.inf),
        ("min_frequency", -math.inf),
        ("n_peaks", 0),
        ("n_peaks", -1),
        ("n_peaks", math.nan),
        ("n_peaks", math.inf),
        ("n_peaks", 1.5),
        ("detrend", "invalid"),
    ],
)
def test_extractor_rejects_invalid_arguments(argument, bad):
    kwargs = dict(signal=np.arange(64), sample_rate=1)
    kwargs[argument] = bad
    with pytest.raises(ValueError, match=argument):
        extract_natural_frequency(**kwargs)


@pytest.mark.parametrize(
    "times",
    [[], [0], [0, 1], [0, 1, math.nan], [0, 1, math.inf], [0, 0, 1], [0, -1, -2]],
)
def test_extractor_rejects_invalid_times(times):
    with pytest.raises(ValueError, match="times"):
        extract_natural_frequency([0, 1, 0], times=times)


@pytest.mark.parametrize("method", ["fft", "welch"])
def test_extractor_boundaries(method):
    # Nyquist bin is a real peak for an alternating record; band above it is empty.
    signal = np.tile([1.0, -1.0], 32)
    result = extract_natural_frequency(
        signal, sample_rate=2, min_frequency=1, n_peaks=1, method=method
    )
    assert result.dominant_frequency == 1
    assert (
        extract_natural_frequency(
            signal, sample_rate=2, min_frequency=2, method=method
        ).peaks
        == []
    )


@pytest.mark.parametrize("method", ["fft", "welch"])
def test_minimum_record_boundary(method):
    if method == "fft":
        # Two samples have an identically zero Hann window, so no gain exists.
        with pytest.raises(ValueError, match="signal"):
            extract_natural_frequency([0, 1], sample_rate=2, method=method)
    else:
        result = extract_natural_frequency(
            [1, -1], sample_rate=2, method=method, min_frequency=1
        )
        assert result.dominant_frequency == 1


@pytest.mark.parametrize(
    "kwargs",
    [
        {"reynolds": 1e308, "nu": 1e308},
        {"reynolds": 1e-300, "nu": 1e-300},
        {"diameter": 1e308},
        {"diameter": 1e-308},
    ],
)
def test_cylinder_rejects_unrepresentable_case(tmp_path, kwargs):
    with pytest.raises(ValueError, match="reynolds|nu|diameter"):
        build_cylinder_case(CylinderConfig(**kwargs), tmp_path)
    assert not list(tmp_path.iterdir())


def test_completed_run_checks_independent_force_balance(tmp_path, monkeypatch):
    """Synthetic measurements exercise Cd and St checks, without force parsing."""
    from digitalmodel.solvers.openfoam.post_processing import OpenFOAMPostProcessor

    cfg = CylinderConfig()
    # Force balance from test_cylinder: F_D = Cd * (rho U^2 / 2) * projected area.
    velocity = cfg.reynolds * cfg.nu / cfg.diameter
    area = cfg.diameter**2  # generated span equals D
    pressure = 1000.0 * velocity**2 / 2
    drag = cylinder_tests.CYLINDER_RE100_CD * pressure * area
    frequency = cylinder_tests.CYLINDER_RE100_STROUHAL * velocity / cfg.diameter
    cycles = 20
    count = 64 * cycles
    fs = frequency * count / cycles
    times = np.arange(count) / fs
    # A start-up drag spike in the first 3 cycles, outside the last 15.
    startup = np.where(np.arange(count) < 3 * 64, drag, 0.0)  # doubles drag
    history = SimpleNamespace(
        times=times,
        total_fx=drag + startup,
        total_fy=np.sin(2 * np.pi * frequency * times + 0.1),
    )
    # The whole-record mean (Cd 1.5525) misses the 5 % gate; the settled one does not.
    whole_cd = np.mean(history.total_fx) / (pressure * area)
    assert whole_cd == pytest.approx(1.35 * 1.15)
    monkeypatch.setattr(cylinder_tests, "solver_capable", lambda path: True)

    def completed(runner, case):
        pp = case / "postProcessing"
        pp.mkdir()
        (pp / "forces.dat").write_text("synthetic parser stub\n")
        return SimpleNamespace(
            status=cylinder_tests.OpenFOAMRunStatus.COMPLETED, error_message=""
        )

    monkeypatch.setattr(cylinder_tests.OpenFOAMRunner, "run", completed)
    monkeypatch.setattr(
        OpenFOAMPostProcessor, "parse_force_file", lambda *args: history
    )
    cylinder_tests.test_cylinder_solve_matches_references(tmp_path)
