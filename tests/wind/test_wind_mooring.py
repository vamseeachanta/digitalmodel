"""Independent checks from supplied held-copy factors, 19 December 2026."""
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.wind.averaging import FroyaTypeModel
from digitalmodel.wind.mooring import comparison, npd_spectrum, spectrum_series, spectrum_study
from digitalmodel.wind.sources import load_register


def hand_values():
    # Solve U30 = (1+a) U0 + 0.043 a U0^2 analytically, not via the module.
    u30 = 60 * 0.514444
    a = -0.41 * 0.06 * math.log(30/3600)
    u0 = 2*u30/(1+a+math.sqrt((1+a)**2+4*0.043*a*u30))
    intensity = 0.06*(1+0.043*u0)
    u60 = u0*(1-0.41*intensity*math.log(60/3600))
    u3 = u0*(1-0.41*intensity*math.log(3/3600))
    q = lambda u: 0.5*1.225*u*u
    return u0, [q(u0), q(0.85*u3), q(u60), q(u60), q(u30), q(u30),
                q(u0/0.753), q(u0/0.706), q(u60), q(u3), q(u60), q(u0), q(u3),
                q(u0*1.145/0.753)]


def test_supplied_force_targets_and_independent_formula():
    u0, expected = hand_values()
    assert u0/0.514444 == pytest.approx(48.252, abs=0.0005)
    targets = [377.4, 504.8, 550.9, 550.9, 583.6, 583.6, 665.6, 757.2,
               550.9, 698.6, 550.9, 377.4, 698.6, 872.6]
    for row, hand, target in zip(comparison(), expected, targets, strict=True):
        assert hand == pytest.approx(target, abs=0.05)
        assert row["F_N"] == pytest.approx(hand, rel=1e-10)
        assert row["F0_N"]+row["averaging_N"]+row["code_factor_N"] == pytest.approx(hand)


def test_ufc_3s_step_agrees_with_the_asce_7_02_curve():
    # UFC Figure 3-5: 1.145/0.753 = 1.5206. ASCE 7-02 Figure C6-2: 1.521, read to about 0.005.
    u0, _ = hand_values()
    row = next(r for r in comparison() if "3 s speed step" in r["code"])
    asce = 0.5*1.225*(u0*1.521)**2
    assert asce == pytest.approx(873.103, abs=0.001)
    assert row["F_N"] == pytest.approx(asce, rel=0.001)


def test_iso_10m_conversion_and_height_guard():
    model = FroyaTypeModel.from_mapping("ISO", load_register()["froya.iso.coefficients"])
    u0, _ = hand_values()
    assert model.speed(u0, 30, 10) == pytest.approx(60*0.514444)
    with pytest.raises(ValueError, match="restricted height"):
        model.speed(u0, 30, 20)


def test_npd_psd_and_parseval():
    # Independent OrcaFlex NPD equations, at f=0.1 Hz and U0=25 m/s.
    expected = 320*2.5**2/(1+(172*0.1*2.5**(-0.75))**0.468)**(5/(3*0.468))
    assert npd_spectrum(0.1, 25) == pytest.approx(expected)
    series = spectrum_series(25, 3)
    f = np.arange(1, 3600)/3600
    psd = 320*2.5**2/(1+(172*f*2.5**(-0.75))**0.468)**(5/(3*0.468))
    assert series.mean() == pytest.approx(25)
    assert series.var() == pytest.approx(psd.sum()/3600, rel=1e-12)
    assert np.array_equal(series, spectrum_series(25, 3))
    assert not np.array_equal(series, spectrum_series(25, 4))


def test_seed_statistics_use_complete_windows():
    rows = spectrum_study()
    assert len(rows) == 10
    u0, _ = hand_values()
    values = spectrum_series(u0, 0)
    # Independent moving sum, rather than convolution from implementation.
    cumulative = np.r_[0, values.cumsum()]
    for seconds, key in ((30, "max_30s_m_s"), (3, "max_3s_m_s")):
        n = seconds*2
        assert rows[0][key] == pytest.approx(max((cumulative[n:]-cumulative[:-n])/n))
    assert rows[0]["peak_N"] == pytest.approx(0.5*1.225*max(values**2))
    assert max(r["peak_N"] for r in rows) > min(r["peak_N"] for r in rows)


@pytest.mark.parametrize("key", ["speed_m_s", "period_s", "rho", "area_m2", "cf"])
@pytest.mark.parametrize("bad", [0, -1, float("nan"), float("inf"), None, True, "", "1", [],
                                 pytest.param(10**400, id="oversized-int")])
def test_invalid_inputs(key, bad):
    with pytest.raises(ValueError):
        comparison(**{key: bad})


def test_report_and_code_sensitivity():
    from digitalmodel.code_sensitivity import code_sensitivity
    from digitalmodel.wind.mooring_report import force_table

    result = code_sensitivity("wind_basis", {"speed_m_s": 60*0.514444, "period_s": 30}, "OCIMF MEG4 (2018)")
    assert result
    page = Path("docs/domains/wind/mooring-wind-basis.md").read_text(encoding="utf-8")
    assert force_table(comparison()) in page


def test_gust_force_overflow_is_refused_even_when_hourly_force_fits():
    # The 377.4 N reference scaled by 3e305 fits, the 872.6 N gust does not.
    with pytest.raises(ValueError, match="force"):
        comparison(area_m2=3e305)
