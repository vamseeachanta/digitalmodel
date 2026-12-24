"""FLife cross-check of the spectral fatigue methods (#5934).

FLife is optional. Tests that call it skip when the package is absent; the
input checks and the import guard run without it.

Pinned values (issue #5934 and docs/oss-landscape/fatigue-pipe-geotech.md,
Table 5, FLife 3.0.1). Bimodal stress PSD on a 0.0005 Hz grid to 2 Hz:
0.08 to 0.14 Hz with variance 300 MPa**2 plus 0.90 to 1.10 Hz with
variance 100 MPa**2. S-N curve DNV-RP-C203 (2011) Table 2-1, class D in air,
first segment as a single slope (m = 3, log10 a = 12.164).

- Dirlik, both libraries: 4.31433e-08 1/s.
- Jiao-Moan, split at 0.5 Hz: 4.88146e-08 1/s.
- Rainflow count of 20 seeded Gaussian histories: mean 4.65352e-08 1/s; the
  pilot reports Dirlik / time domain 0.927 and Jiao-Moan / time domain 1.049.
"""

from __future__ import annotations

import importlib.util
import sys

import numpy as np
import pytest

from digitalmodel.fatigue import spectral_flife_crosscheck as xc

HAS_FLIFE = importlib.util.find_spec("FLife") is not None
needs_flife = pytest.mark.skipif(not HAS_FLIFE, reason="optional package FLife is absent")

M, LOG_A = 3.0, 12.164
F = np.arange(0.0, 2.0 + 0.00025, 0.0005)
TIME_DOMAIN = 4.65352e-08
_trapezoid = getattr(np, "trapezoid", None) or np.trapz


def _band(f_lo, f_hi, variance):
    g = np.where((F >= f_lo) & (F <= f_hi), 1.0, 0.0)
    return variance * g / _trapezoid(g, F)


BIMODAL = _band(0.08, 0.14, 300.0) + _band(0.90, 1.10, 100.0)


def _rel(expected, rel):
    return pytest.approx(expected, rel=rel, abs=0.0)


@needs_flife
def test_bimodal_case_matches_the_pinned_pilot_values():
    dirlik, jiao_moan = xc.crosscheck_spectral_fatigue(F, BIMODAL, M, LOG_A, split_hz=0.5)
    assert dirlik["method"] == "dirlik"
    assert dirlik["digitalmodel"] == _rel(4.31433e-08, 1e-5)
    assert dirlik["flife"] == _rel(4.31433e-08, 1e-5)
    assert abs(dirlik["relative_difference"]) < 1e-12
    assert jiao_moan["method"] == "jiao_moan"
    assert (jiao_moan["digitalmodel"], jiao_moan["relative_difference"]) == (None, None)
    assert jiao_moan["split_hz"] == 0.5
    assert jiao_moan["flife"] == _rel(4.88146e-08, 1e-5)
    # Ratios to the rainflow reference recorded by the pilot.
    assert dirlik["flife"] / TIME_DOMAIN == _rel(0.927, 1e-3)
    assert jiao_moan["flife"] / TIME_DOMAIN == _rel(1.049, 1e-3)


@needs_flife
def test_split_frequency_is_used():
    # Inside the modal gap the split moves nothing; a split inside the upper
    # mode changes the two bands and the estimate.
    gap = xc.crosscheck_spectral_fatigue(F, BIMODAL, M, LOG_A, split_hz=0.3)[1]["flife"]
    middle = xc.crosscheck_spectral_fatigue(F, BIMODAL, M, LOG_A, split_hz=0.5)[1]["flife"]
    assert gap == _rel(middle, 1e-12)
    inside = xc.crosscheck_spectral_fatigue(F, BIMODAL, M, LOG_A, split_hz=1.0)[1]["flife"]
    assert inside != _rel(gap, 1e-3)


@needs_flife
def test_numpy_scalars_are_accepted():
    rows = xc.crosscheck_spectral_fatigue(
        list(F), list(BIMODAL), np.int64(3), np.float64(LOG_A), split_hz=np.float32(0.5)
    )
    assert rows[0]["flife"] == _rel(4.31433e-08, 1e-5)


def test_versions_and_amplitude_intercept():
    assert xc.flife_version()["tested"] == "3.0.1"
    # Range curve N = a / S**3 equals amplitude curve N = C / s_a**3 at S = 2 s_a.
    assert xc.amplitude_intercept(3, 12.164) == _rel(10**12.164 / 8.0, 1e-15)


def test_absent_flife_names_the_extra(monkeypatch):
    monkeypatch.setitem(sys.modules, "FLife", None)  # import FLife raises ModuleNotFoundError
    with pytest.raises(ImportError, match=r"digitalmodel\[flife\]"):
        xc.crosscheck_spectral_fatigue(F, BIMODAL, M, LOG_A, split_hz=0.5)


def test_broken_flife_dependency_is_raised_not_hidden(tmp_path, monkeypatch):
    (tmp_path / "FLife.py").write_text("import missing_dependency_5934\n")
    monkeypatch.syspath_prepend(str(tmp_path))
    monkeypatch.delitem(sys.modules, "FLife", raising=False)
    with pytest.raises(ModuleNotFoundError) as caught:
        xc.crosscheck_spectral_fatigue(F, BIMODAL, M, LOG_A, split_hz=0.5)
    assert caught.value.name == "missing_dependency_5934"


def test_split_frequency_is_required():
    with pytest.raises(TypeError):
        xc.crosscheck_spectral_fatigue(F, BIMODAL, M, LOG_A)


@pytest.mark.parametrize(
    "kwargs, message",
    [
        (dict(split_hz=float("nan")), "split_hz"),
        (dict(split_hz=0.0), "split_hz"),
        (dict(split_hz=2.0), "split_hz"),
        (dict(split_hz=-0.5), "split_hz"),
        (dict(split_hz=True), "split_hz"),
        (dict(split_hz="0.5"), "split_hz"),
        (dict(split_hz=0.05), "one band without variance"),  # below the wave band
        (dict(split_hz=1.5), "one band without variance"),  # above the structural mode
        (dict(sn_slope=0.5), "sn_slope"),
        (dict(sn_slope=float("inf")), "sn_slope"),
        (dict(sn_intercept=10**12.164), "log10"),
        (dict(sn_intercept=float("nan")), "log10"),
        (dict(psd=-BIMODAL), "non-negative"),
        (dict(psd=np.zeros_like(BIMODAL)), "at least one positive"),
        (dict(psd=np.where(F > 1.9, np.nan, BIMODAL)), "finite"),
        (dict(frequency=F[::-1]), "strictly increasing"),
        (dict(frequency=F - 0.1), "non-negative"),
        (dict(psd=BIMODAL[:-1]), "equal length"),
        (dict(frequency=[0.0, 1.0], psd=[1.0, 1.0]), "at least 3"),
        (dict(psd=["a"] * F.size), "numeric"),
    ],
)
def test_unusable_inputs_are_refused_before_flife_runs(kwargs, message, monkeypatch):
    monkeypatch.setattr(xc, "_backend", lambda: pytest.fail("FLife reached with a bad input"))
    args = dict(frequency=F, psd=BIMODAL, sn_slope=M, sn_intercept=LOG_A, split_hz=0.5) | kwargs
    split = args.pop("split_hz")
    with pytest.raises(ValueError, match=message):
        xc.crosscheck_spectral_fatigue(**args, split_hz=split)
