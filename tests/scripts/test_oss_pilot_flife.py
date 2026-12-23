"""FLife pilot (scripts/oss_pilots/flife_pilot.py) against pinned values.

FLife is optional and is not a dependency of digitalmodel. Tests that call it
skip when the package is absent; the tolerance guard, S-N curve, time-domain
reference and skip-path tests run without it. Hand value:

* Narrow-band (Bendat) damage rate for a rectangular band 0.15 to 0.17 Hz,
  variance 400 MPa**2, DNV-RP-C203 (2011) Table 2-1 class D in air first
  segment (m = 3, log10 a = 12.164):
  D = nu0 * (2 sqrt(2) sigma)**3 * Gamma(2.5) / 10**12.164, with
  nu0 = sqrt((f2**3 - f1**3) / (3 (f2 - f1))) the zero up-crossing rate.

Comparisons use :func:`_rel`, a purely relative tolerance. ``pytest.approx``
otherwise adds an absolute tolerance of 1e-12, which at damage rates near
1e-8 1/s exceeds the requested relative tolerance (2.3e-5 at 4.31433e-8 1/s).
"""

from __future__ import annotations

import importlib.util
import math
import sys
from pathlib import Path

import numpy as np
import pytest

_PATH = Path(__file__).resolve().parents[2] / "scripts" / "oss_pilots" / "flife_pilot.py"
_spec = importlib.util.spec_from_file_location("flife_pilot", _PATH)
pilot = importlib.util.module_from_spec(_spec)
sys.modules.setdefault("flife_pilot", pilot)
_spec.loader.exec_module(pilot)

HAS_FLIFE = importlib.util.find_spec("FLife") is not None
needs_flife = pytest.mark.skipif(not HAS_FLIFE, reason="optional package FLife is absent")

SHARED = ("narrow_band", "wirsching_light", "dirlik", "benasciutti_tovo")


def _rel(expected, rel):
    """Purely relative ``pytest.approx`` (no 1e-12 absolute floor)."""
    return pytest.approx(expected, rel=rel, abs=0.0)


@pytest.mark.parametrize("kind", [float, np.float64, np.float32])
@pytest.mark.parametrize("rel", [1e-12, 1e-5])
def test_rel_rejects_review_perturbation(kind, rel):
    # The second reader's counterexample: Dirlik 4.31433e-8 1/s raised by
    # 2e-5 relative (8.63e-13 1/s) passed rel=1e-12 and rel=1e-5 with the
    # default absolute tolerance.
    x = 4.31433e-08
    assert kind(x * 1.00002) != _rel(kind(x), rel)
    assert kind(x) == _rel(kind(x), rel)


@pytest.mark.parametrize("bad", [float("nan"), np.nan, float("inf"), 0.0, np.int64(0)])
def test_rel_rejects_unusual_actuals(bad):
    assert bad != _rel(4.31433e-08, 1e-5)


def test_rel_accepts_numpy_integers():
    assert np.int64(3) == _rel(3, 1e-12)
    assert np.int32(3) != _rel(3.0000001, 1e-12)


def _compute_rates():
    # No importorskip here: it turns any ModuleNotFoundError raised while
    # importing FLife (for example a missing FLife dependency) into a skip.
    # Genuine absence is handled by ``needs_flife``; a broken FLife must fail.
    m, log_a = pilot.sn_curve()
    f = pilot.frequency_axis()
    out = {}
    for name, psd in pilot.psd_cases().items():
        out[name] = (
            pilot.in_house_rates(f, psd, m, log_a),
            pilot.flife_rates(f, psd, m, log_a, pilot.SPLIT_HZ[name]),
        )
    return out


@pytest.fixture(scope="module")
def rates():
    return _compute_rates()


def test_broken_flife_dependency_errors_not_skips(tmp_path, monkeypatch):
    # The second reader's repro: an FLife that is discoverable but whose
    # import fails on a missing dependency must raise, not skip.
    (tmp_path / "FLife.py").write_text("import missing_dependency_5949\n")
    monkeypatch.syspath_prepend(str(tmp_path))
    monkeypatch.delitem(sys.modules, "FLife", raising=False)
    assert importlib.util.find_spec("FLife") is not None
    try:
        _compute_rates()
    except ModuleNotFoundError as exc:
        assert exc.name == "missing_dependency_5949"
    except pytest.skip.Exception:  # a BaseException; pytest.raises misses it
        pytest.fail("a broken FLife import was reported as a skip")
    else:
        pytest.fail("a broken FLife import raised nothing")


def test_sn_curve_is_c203_d_air():
    assert pilot.sn_curve() == (3.0, 12.164)
    # Range curve N = a / S**3 equals amplitude curve N = C / s_a**3 at S = 2 s_a.
    assert pilot.amplitude_intercept(3.0, 12.164) == _rel(10**12.164 / 8.0, 1e-15)
    assert pilot.amplitude_intercept(np.int64(3), np.float64(12.164)) == _rel(10**12.164 / 8.0, 1e-15)


@needs_flife
def test_narrow_band_hand_value(rates):
    f1, f2, var = 0.15, 0.17, 400.0
    nu0 = math.sqrt((f2**3 - f1**3) / (3.0 * (f2 - f1)))
    hand = nu0 * (2.0 * math.sqrt(2.0) * math.sqrt(var)) ** 3 * math.gamma(2.5) / 10**12.164
    ours, theirs = rates["narrow"]
    # Discrete band on a 0.0005 Hz grid versus the continuous rectangle.
    assert ours["narrow_band"] == _rel(hand, 2e-3)
    assert theirs["narrow_band"] == _rel(hand, 2e-3)


@needs_flife
@pytest.mark.parametrize("case", ["narrow", "bimodal"])
@pytest.mark.parametrize("method", SHARED)
def test_shared_methods_agree(rates, case, method):
    ours, theirs = rates[case]
    assert theirs[method] == _rel(ours[method], 1e-12)


@needs_flife
def test_pinned_bimodal_rates(rates):
    ours, theirs = rates["bimodal"]
    assert ours["dirlik"] == _rel(4.31433e-08, 1e-5)
    assert ours["benasciutti_tovo"] == _rel(4.72636e-08, 1e-5)
    assert theirs["jiao_moan"] == _rel(4.88146e-08, 1e-5)
    # FLife's default equal-area split cuts inside the wave band, not at the
    # modal gap, and more than doubles the Jiao-Moan estimate.
    assert theirs["jiao_moan_default_split"] > 2.0 * theirs["jiao_moan"]


@needs_flife
def test_two_band_estimates_exceed_reference(rates):
    # Published claim (fatigue-pipe-geotech.md, Findings): Benasciutti-Tovo,
    # alpha-0.75 and Jiao-Moan all exceed the 20-seed rainflow mean
    # 4.65352e-8 1/s by 0.38 % to 4.90 %; Dirlik is 7.29 % below it.
    _, theirs = rates["bimodal"]
    ref = 4.65352079e-08
    assert theirs["benasciutti_tovo"] / ref == _rel(1.015652, 1e-6)
    assert theirs["alpha075"] / ref == _rel(1.003819, 1e-6)
    assert theirs["jiao_moan"] / ref == _rel(1.048981, 1e-6)
    assert 1.0 - theirs["dirlik"] / ref == _rel(0.072889, 1e-4)


def test_time_domain_reference_bimodal():
    m, log_a = pilot.sn_curve()
    f = pilot.frequency_axis()
    psd = pilot.psd_cases()["bimodal"]
    mean, sd = pilot.time_domain_rate(f, psd, m, log_a, seeds=(1, 2, 3))
    # 20-seed mean is 4.6535e-08 1/s with a 1.0 % per-seed spread.
    assert mean == _rel(4.6535e-08, 0.03)
    assert sd / mean < 0.03


def _raise(exc):
    def f():
        raise exc
    return f


def test_main_skips_only_when_flife_absent(monkeypatch, capsys):
    monkeypatch.setattr(pilot, "_flife", _raise(ModuleNotFoundError("No module named 'FLife'", name="FLife")))
    assert pilot.main() == 0
    assert "FLife is not installed" in capsys.readouterr().err


@pytest.mark.parametrize(
    "exc",
    [
        ModuleNotFoundError("No module named 'fatpack'", name="fatpack"),
        ImportError("cannot import name 'x' from 'FLife'", name="FLife"),
    ],
)
def test_main_surfaces_broken_flife_dependency(monkeypatch, exc):
    monkeypatch.setattr(pilot, "_flife", _raise(exc))
    with pytest.raises(ImportError):
        pilot.main()


def test_installed_version_reported_separately(monkeypatch):
    monkeypatch.setattr(pilot, "_installed_version", lambda: "9.9.9")
    assert pilot.flife_versions() == {"tested": "3.0.1", "installed": "9.9.9"}
    monkeypatch.setattr(pilot, "_installed_version", lambda: None)
    assert pilot.flife_versions() == {"tested": "3.0.1", "installed": None}
