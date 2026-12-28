"""Synthetic fatigue and motion spectra with independent integral checks."""

import csv
import errno
import multiprocessing
import os
import socket
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor, wait
from pathlib import Path
from threading import Event
from unittest.mock import patch

import numpy as np
import pytest

from digitalmodel.spectral_fatigue import workflow as fatigue
from digitalmodel.vessel_seakeeping import workflow as motions


@pytest.fixture
def stress(tmp_path):
    return dict(output_dir=tmp_path, method="narrow_band", design_life_years=25, dff=3,
                sn_curve=dict(slope=3, log_intercept=12),
                locations=[dict(id="A", sea_states=[dict(
                    frequency_Hz=[0, .1, .2, .3, .4],
                    stress_psd_MPa2_Hz=[0, 100, 400, 100, 0])])])


@pytest.mark.parametrize("field,value", [
    ("frequency_Hz", [0, .2, .1, .3, .4]),
    ("frequency_Hz", [-.1, .1, .2, .3, .4]),
    ("frequency_Hz", [0, .1, .1, .3, .4]),
    ("frequency_Hz", [False, .1, .2, .3, .4]),
    ("stress_psd_MPa2_Hz", [0, 100, -30, 100, 0]),
    ("stress_psd_MPa2_Hz", [0, 100, np.nan, 100, 0]),
    ("stress_psd_MPa2_Hz", [0, 100, True, 100, 0]),
    ("dff", .4), ("dff", np.nan), ("design_life_years", True),
    ("slope", np.bool_(True)), ("log_intercept", 1e12),
])
def test_invalid_stress_inputs(stress, field, value):
    state = stress["locations"][0]["sea_states"][0]
    if field in state:
        state[field] = value
    elif field in stress:
        stress[field] = value
    else:
        stress["sn_curve"][field] = value
    with pytest.raises(ValueError, match="dff|factor" if field == "dff" else field):
        fatigue.router(dict(spectral_fatigue=stress))


@pytest.mark.parametrize("method", fatigue.METHODS)
def test_quarter_year_exposure_with_calm_remainder(stress, method):
    stress["method"] = method
    full = fatigue.router(dict(spectral_fatigue=stress))["spectral_fatigue"]["locations"][0]
    states = stress["locations"][0]["sea_states"]
    states[0]["occurrence_fraction"] = .25
    states.append(dict(states[0], occurrence_fraction=.75, stress_psd_MPa2_Hz=[0]*5))
    result = fatigue.router(dict(spectral_fatigue=stress))["spectral_fatigue"]
    assert result["locations"][0]["annual_damage"] == pytest.approx(.25 * full["annual_damage"])
    if method == "narrow_band":
        # Dirlik and Benasciutti (2021), Eq. 5, V=60 MPa² and B=2.6 MPa² Hz².
        assert result["governing_fatigue_life_years"] == pytest.approx(43.556, abs=.001)


@pytest.mark.parametrize("existing", [True, False])
def test_failed_summary_preserves_pair(stress, tmp_path, monkeypatch, existing):
    if existing:
        fatigue.router(dict(spectral_fatigue=stress))
    before = {p: p.read_bytes() for p in tmp_path.glob("*.csv")}
    stress["sn_curve"]["log_intercept"] = 13
    replace = os.replace

    def locked_summary(src, dst):
        if Path(dst).name.endswith("_summary.csv") and Path(dst).parent == tmp_path:
            raise PermissionError("locked summary")
        return replace(src, dst)

    monkeypatch.setattr(os, "replace", locked_summary)
    with pytest.raises(PermissionError):
        fatigue.router(dict(spectral_fatigue=stress))
    assert {p: p.read_bytes() for p in tmp_path.glob("*.csv")} == before
    assert not list(tmp_path.glob(".*.previous"))



def test_failed_restore_keeps_previous_detail(stress, tmp_path, monkeypatch):
    fatigue.router(dict(spectral_fatigue=stress))
    before = {p.name: p.read_bytes() for p in tmp_path.glob("*.csv")}
    (old_detail,) = [p for p in before if not p.endswith("_summary.csv")]
    stress["sn_curve"]["log_intercept"] = 13
    replace = os.replace
    published = []

    def locked(src, dst):
        # The summary is held open, and the new detail is opened for reading
        # as soon as it is published, so restoring it fails too.
        if Path(dst) == tmp_path / old_detail:
            if published:
                raise PermissionError("locked detail")
            published.append(dst)
        elif Path(dst).parent == tmp_path and Path(dst).name.endswith("_summary.csv"):
            raise PermissionError("locked summary")
        return replace(src, dst)

    monkeypatch.setattr(os, "replace", locked)
    with pytest.raises(OSError, match="previous detail CSV kept at") as raised:
        fatigue.router(dict(spectral_fatigue=stress))
    (backup,) = tmp_path.glob(f".{old_detail}.*.previous")
    assert str(backup) in str(raised.value)
    assert backup.read_bytes() == before[old_detail]
    assert (tmp_path / old_detail).read_bytes() != before[old_detail]


@pytest.mark.parametrize("existing", [True, False])
def test_cancelled_summary_preserves_pair(stress, tmp_path, monkeypatch, existing):
    # Ctrl+C (KeyboardInterrupt) just before the summary is replaced.
    if existing:
        fatigue.router(dict(spectral_fatigue=stress))
    before = {p: p.read_bytes() for p in tmp_path.glob("*.csv")}
    stress["sn_curve"]["log_intercept"] = 13
    replace = os.replace

    def interrupted(src, dst):
        if Path(dst).name.endswith("_summary.csv") and Path(dst).parent == tmp_path:
            raise KeyboardInterrupt
        return replace(src, dst)

    monkeypatch.setattr(os, "replace", interrupted)
    with pytest.raises(KeyboardInterrupt):
        fatigue.router(dict(spectral_fatigue=stress))
    assert {p: p.read_bytes() for p in tmp_path.glob("*.csv")} == before
    assert not list(tmp_path.glob(".*.previous"))


@pytest.mark.parametrize("existing", [False, True])
def test_cancelled_writer_cannot_undo_another_run(stress, tmp_path, monkeypatch, existing):
    def publish(intercept):
        curve = dict(stress["sn_curve"], log_intercept=np.int32(intercept))
        return fatigue.router(dict(spectral_fatigue=dict(stress, sn_curve=curve)))

    if existing:
        publish(12)
    at_summary = Event()
    cancel = Event()
    second_staged = Event()
    replace = os.replace
    write_csv = fatigue._write_csv

    def pause_first(src, dst):
        if Path(dst).name.endswith("_summary.csv") and not at_summary.is_set():
            at_summary.set()
            assert cancel.wait(10)
            raise KeyboardInterrupt
        return replace(src, dst)

    def observe_staging(path, rows):
        write_csv(path, rows)
        if at_summary.is_set() and path.name.endswith("_summary.csv"):
            second_staged.set()

    monkeypatch.setattr(os, "replace", pause_first)
    monkeypatch.setattr(fatigue, "_write_csv", observe_staging)
    with ThreadPoolExecutor(max_workers=2) as pool:
        first = pool.submit(publish, 13)
        try:
            assert at_summary.wait(10)
            second = pool.submit(publish, 14)
            assert second_staged.wait(10)
            # Give an unprotected writer time to finish before cancellation.
            completed, _ = wait([second], timeout=0.5)
        finally:
            cancel.set()
        with pytest.raises(KeyboardInterrupt):
            first.result(timeout=10)
        result = second.result(timeout=10)["spectral_fatigue"]

    # Narrow-band damage for V = 60 and B = 2.6 scales as 10**(-intercept).
    for key, column in (("results_csv", "damage_per_year_weighted"),
                        ("summary_csv", "annual_damage")):
        with open(result[key], newline="", encoding="utf-8") as stream:
            assert float(next(csv.DictReader(stream))[column]) == pytest.approx(0.0009183602374780563)
    assert not completed
    assert not list(tmp_path.glob(".*.previous"))


def _cancel_at_summary(stress, start, at_summary, cancel):
    replace = os.replace

    def interrupt(src, dst):
        if Path(dst).name.endswith("_summary.csv"):
            at_summary.set()
            assert cancel.wait(15)
            raise KeyboardInterrupt
        return replace(src, dst)

    assert start.wait(15)
    stress["sn_curve"]["log_intercept"] = np.int32(13)
    with patch.object(os, "replace", interrupt), pytest.raises(KeyboardInterrupt):
        fatigue.router(dict(spectral_fatigue=stress))


@pytest.mark.skipif(os.name != "posix", reason="POSIX stale-owner recovery")
@pytest.mark.parametrize("existing", [False, True])
def test_stale_lock_contenders_preserve_completed_pair(stress, tmp_path, monkeypatch, existing):
    import fcntl

    if existing:
        fatigue.router(dict(spectral_fatigue=stress))
    detail = fatigue._results_csv_path({}, stress)
    lock = tmp_path / f".{detail.name}.lock"
    with subprocess.Popen([sys.executable, "-c", "pass"]) as owner:
        owner.wait()
    lock.write_text(f"{owner.pid}\n{socket.gethostname()}\n", encoding="utf-8")

    ctx = multiprocessing.get_context("spawn")
    start, at_summary, cancel = ctx.Event(), ctx.Event(), ctx.Event()
    first = ctx.Process(target=_cancel_at_summary, args=(stress, start, at_summary, cancel))
    rename, flock = Path.rename, fcntl.flock

    # Pause the contender just before it acts on the stale PID (old lock)
    # or requests the kernel lock. Let the other process publish detail.
    def before_rename(path, target):
        if path == lock:
            start.set()
            assert at_summary.wait(15)
        return rename(path, target)

    def before_flock(fd, operation):
        if operation & fcntl.LOCK_EX and not start.is_set():
            start.set()
            assert at_summary.wait(15)
            try:
                return flock(fd, operation)
            except BlockingIOError:
                cancel.set()  # The contender must wait through rollback.
                raise
        return flock(fd, operation)

    first.start()
    try:
        monkeypatch.setattr(Path, "rename", before_rename)
        monkeypatch.setattr(fcntl, "flock", before_flock)
        stress["sn_curve"]["log_intercept"] = np.int32(14)
        result = fatigue.router(dict(spectral_fatigue=stress))["spectral_fatigue"]
    finally:
        cancel.set()
        first.join()
    assert first.exitcode == 0
    for key, column in (("results_csv", "damage_per_year_weighted"),
                        ("summary_csv", "annual_damage")):
        with open(result[key], newline="", encoding="utf-8") as stream:
            assert float(next(csv.DictReader(stream))[column]) == pytest.approx(0.0009183602374780567)
    assert not list(tmp_path.glob(".*.previous"))


@pytest.mark.skipif(os.name != "posix", reason="POSIX flock fallback")
def test_unsupported_flock_preserves_pair(stress, tmp_path, monkeypatch):
    import fcntl

    fatigue.router(dict(spectral_fatigue=stress))
    before = {p: p.read_bytes() for p in tmp_path.glob("*.csv")}
    stress["sn_curve"]["log_intercept"] = 13

    def unsupported(fd, operation):
        raise OSError(errno.ENOSYS, "flock unavailable")

    monkeypatch.setattr(fcntl, "flock", unsupported)
    with pytest.raises(OSError, match="OS locking"):
        fatigue.router(dict(spectral_fatigue=stress))
    assert {p: p.read_bytes() for p in tmp_path.glob("*.csv")} == before
    assert not list(tmp_path.glob(".*.previous"))


def test_interrupt_after_publish_keeps_new_pair(stress, tmp_path, monkeypatch):
    fatigue.router(dict(spectral_fatigue=stress))
    stress["sn_curve"]["log_intercept"] = 13
    replace = os.replace

    def late(src, dst):
        replace(src, dst)
        if Path(dst).name.endswith("_summary.csv") and Path(dst).parent == tmp_path:
            raise KeyboardInterrupt

    monkeypatch.setattr(os, "replace", late)
    with pytest.raises(KeyboardInterrupt):
        fatigue.router(dict(spectral_fatigue=stress))
    (detail,) = [p for p in tmp_path.glob("*.csv") if not p.name.endswith("_summary.csv")]
    (summary,) = tmp_path.glob("*_summary.csv")
    # S-N intercept 13 is ten times 12, so annual damage falls tenfold.
    with detail.open(newline="", encoding="utf-8") as stream:
        damage = float(next(csv.DictReader(stream))["damage_per_year_weighted"])
    with summary.open(newline="", encoding="utf-8") as stream:
        annual = float(next(csv.DictReader(stream))["annual_damage"])
    assert damage == pytest.approx(0.0091836024)
    assert annual == pytest.approx(0.0091836024)
    assert not list(tmp_path.glob(".*.previous"))


def test_cancelled_restore_keeps_previous_detail(stress, tmp_path, monkeypatch):
    fatigue.router(dict(spectral_fatigue=stress))
    before = {p.name: p.read_bytes() for p in tmp_path.glob("*.csv")}
    (old_detail,) = [p for p in before if not p.endswith("_summary.csv")]
    stress["sn_curve"]["log_intercept"] = 13
    replace = os.replace
    published = []

    def interrupted(src, dst):
        if Path(dst) == tmp_path / old_detail:
            if published:
                raise KeyboardInterrupt
            published.append(dst)
        elif Path(dst).parent == tmp_path and Path(dst).name.endswith("_summary.csv"):
            raise PermissionError("locked summary")
        return replace(src, dst)

    monkeypatch.setattr(os, "replace", interrupted)
    with pytest.raises(KeyboardInterrupt):
        fatigue.router(dict(spectral_fatigue=stress))
    (backup,) = tmp_path.glob(f".{old_detail}.*.previous")
    assert backup.read_bytes() == before[old_detail]


@pytest.fixture
def vessel(tmp_path):
    return dict(output_dir=tmp_path, required_operability_pct=90,
                rao_frequency_rad_s=[.4, 2], sea_states=[dict(hs=1, tp=8)],
                dofs=[dict(name="heave", rao_amplitude=[1, 1], criterion=.75)])


@pytest.mark.parametrize("field,value", [
    ("required_operability_pct", True), ("required_operability_pct", 101),
    ("required_operability_pct", np.inf), ("gamma", True),
    ("rao_frequency_rad_s", [True, 2]), ("rao_amplitude", [1, True]),
    ("criterion", np.bool_(True)), ("probability", np.nan), ("probability", np.inf),
    ("probability", True), ("tp", np.inf), ("hs", True),
    ("sea_states", [None]), ("dofs", [None]),
])
def test_invalid_motion_inputs(vessel, field, value):
    if field in ("hs", "tp", "probability"):
        vessel["sea_states"][0][field] = value
    elif field in ("criterion", "rao_amplitude"):
        vessel["dofs"][0][field] = value
    else:
        vessel[field] = value
    with pytest.raises(ValueError, match=field):
        motions.router(dict(vessel_seakeeping=vessel))


def test_roll_resonance_below_wave_peak(vessel):
    vessel.update(spectrum_type="bretschneider", sea_states=[dict(hs=1.5, tp=4.5)],
                  rao_frequency_rad_s=[.2, .7, .75, .8, .85, .9, 4],
                  dofs=[dict(name="roll", rao_amplitude=[0, 0, 5, 20, 5, 0, 0],
                             criterion=.1)])
    result = motions.router(dict(vessel_seakeeping=vessel))
    with open(result["vessel_seakeeping"]["results_csv"], newline="", encoding="utf-8") as stream:
        amplitude = float(next(csv.DictReader(stream))["significant_amplitude"])
    # Integrate the piecewise-linear RAO squared against the Bretschneider
    # CDF exp(-1.25 (2π/(4.5ω))^4), normalized over [0.2, 4] rad/s.
    assert amplitude == pytest.approx(.09966547, abs=2e-6)
    assert result["screening_status"] == "pass"


def test_refined_roll_and_heave_drive_joint_verdict(vessel):
    vessel.update(
        required_operability_pct=70, spectrum_type="bretschneider",
        rao_frequency_rad_s=[.2, .7, .75, .8, .85, .9, 4],
        dofs=[dict(name="heave", rao_amplitude=[1] * 7, criterion=.8),
              dict(name="roll", rao_amplitude=[0, 0, 5, 20, 5, 0, 0], criterion=.1)],
        sea_states=[dict(hs=1.5, tp=4.5, probability=.5),
                    dict(hs=2, tp=3.5, probability=.25),
                    dict(hs=1, tp=8, probability=.25)])
    result = motions.router(dict(vessel_seakeeping=vessel))["vessel_seakeeping"]
    # At 4.5 s, refined roll is 0.0996655 degrees and unit heave is Hs/2.
    # Each axis passes one other state, but only this half passes both.
    assert [s["failing_dofs"] for s in result["joint_sea_states"]] == [[], ["heave"], ["roll"]]
    assert [d["operability_pct"] for d in result["dofs"]] == pytest.approx([75, 75])
    assert result["joint_operability_pct"] == pytest.approx(50)
    assert result["screening_status"] == "fail"


def _narrow_roll(vessel, hs, tp):
    vessel.update(spectrum_type="bretschneider", sea_states=[dict(hs=hs, tp=tp)],
                  rao_frequency_rad_s=[.2, .7, .75, .8, .85, .9, 4],
                  dofs=[dict(name="roll", rao_amplitude=[0, 0, 5, 20, 5, 0, 0],
                             criterion=.1)])
    result = motions.router(dict(vessel_seakeeping=vessel))
    with open(result["vessel_seakeeping"]["results_csv"], newline="", encoding="utf-8") as stream:
        return result, float(next(csv.DictReader(stream))["significant_amplitude"])


def test_far_tail_roll_converges_with_more_refinement(vessel):
    # Tp = 3.5 s puts the 0.8 rad/s roll peak far below the wave peak. The
    # eighth doubling changes m0 by 0.0011725 %, the ninth by 0.0002931 %.
    result, amplitude = _narrow_roll(vessel, 1, 3.5)
    assert amplitude == pytest.approx(3.9640676e-05, rel=1e-6)
    assert result["screening_status"] == "pass"


def test_unconverged_variance_kept_only_when_verdict_is_settled(vessel, monkeypatch):
    from digitalmodel.hydrodynamics import seakeeping
    # Four doublings: significant amplitude moves 6e-8° < 1e-6 × 0.1°.
    monkeypatch.setattr(seakeeping, "MAX_SPECTRUM_REFINEMENTS", 4)
    result, amplitude = _narrow_roll(vessel, 1, 3.5)
    assert amplitude == pytest.approx(3.9661e-05, rel=1e-4)
    assert result["screening_status"] == "pass"
    # Three doublings: the last move, 2.4e-7°, exceeds 1e-7°.
    monkeypatch.setattr(seakeeping, "MAX_SPECTRUM_REFINEMENTS", 3)
    with pytest.raises(ValueError, match="did not converge"):
        _narrow_roll(vessel, 1, 3.5)
