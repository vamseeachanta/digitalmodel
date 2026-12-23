"""FLife pilot (scripts/oss_pilots/flife_pilot.py) against pinned values.

Skips cleanly when the optional package ``FLife`` is absent; it is not a
dependency of digitalmodel. Hand value:

* Narrow-band (Bendat) damage rate for a rectangular band 0.15 to 0.17 Hz,
  variance 400 MPa**2, DNV-RP-C203 (2011) Table 2-1 class D in air first
  segment (m = 3, log10 a = 12.164):
  D = nu0 * (2 sqrt(2) sigma)**3 * Gamma(2.5) / 10**12.164, with
  nu0 = sqrt((f2**3 - f1**3) / (3 (f2 - f1))) the zero up-crossing rate.
"""

from __future__ import annotations

import importlib.util
import math
import sys
from pathlib import Path

import pytest

pytest.importorskip("FLife")

_PATH = Path(__file__).resolve().parents[2] / "scripts" / "oss_pilots" / "flife_pilot.py"
_spec = importlib.util.spec_from_file_location("flife_pilot", _PATH)
pilot = importlib.util.module_from_spec(_spec)
sys.modules.setdefault("flife_pilot", pilot)
_spec.loader.exec_module(pilot)

SHARED = ("narrow_band", "wirsching_light", "dirlik", "benasciutti_tovo")


@pytest.fixture(scope="module")
def rates():
    m, log_a = pilot.sn_curve()
    f = pilot.frequency_axis()
    out = {}
    for name, psd in pilot.psd_cases().items():
        out[name] = (
            pilot.in_house_rates(f, psd, m, log_a),
            pilot.flife_rates(f, psd, m, log_a, pilot.SPLIT_HZ[name]),
        )
    return out


def test_sn_curve_is_c203_d_air():
    assert pilot.sn_curve() == (3.0, 12.164)
    # Range curve N = a / S**3 equals amplitude curve N = C / s_a**3 at S = 2 s_a.
    assert pilot.amplitude_intercept(3.0, 12.164) == pytest.approx(10**12.164 / 8.0, rel=1e-15)


def test_narrow_band_hand_value(rates):
    f1, f2, var = 0.15, 0.17, 400.0
    nu0 = math.sqrt((f2**3 - f1**3) / (3.0 * (f2 - f1)))
    hand = nu0 * (2.0 * math.sqrt(2.0) * math.sqrt(var)) ** 3 * math.gamma(2.5) / 10**12.164
    ours, theirs = rates["narrow"]
    # Discrete band on a 0.0005 Hz grid versus the continuous rectangle.
    assert ours["narrow_band"] == pytest.approx(hand, rel=2e-3)
    assert theirs["narrow_band"] == pytest.approx(hand, rel=2e-3)


@pytest.mark.parametrize("case", ["narrow", "bimodal"])
@pytest.mark.parametrize("method", SHARED)
def test_shared_methods_agree(rates, case, method):
    ours, theirs = rates[case]
    assert theirs[method] == pytest.approx(ours[method], rel=1e-12)


def test_pinned_bimodal_rates(rates):
    ours, theirs = rates["bimodal"]
    assert ours["dirlik"] == pytest.approx(4.31433e-08, rel=1e-5)
    assert ours["benasciutti_tovo"] == pytest.approx(4.72636e-08, rel=1e-5)
    assert theirs["jiao_moan"] == pytest.approx(4.88146e-08, rel=1e-5)
    # FLife's default equal-area split cuts inside the wave band, not at the
    # modal gap, and more than doubles the Jiao-Moan estimate.
    assert theirs["jiao_moan_default_split"] > 2.0 * theirs["jiao_moan"]


def test_time_domain_reference_bimodal():
    m, log_a = pilot.sn_curve()
    f = pilot.frequency_axis()
    psd = pilot.psd_cases()["bimodal"]
    mean, sd = pilot.time_domain_rate(f, psd, m, log_a, seeds=(1, 2, 3))
    # 20-seed mean is 4.6535e-08 1/s with a 1.0 % per-seed spread.
    assert mean == pytest.approx(4.6535e-08, rel=0.03)
    assert sd / mean < 0.03
