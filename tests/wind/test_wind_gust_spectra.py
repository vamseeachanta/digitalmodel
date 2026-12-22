"""API and NPD gust spectra side by side: published equations, hand checks and page upkeep.

Sources: API RP 2SK (2005) Appendix B. API spectrum B.3.2, Eq. B.14 (p60), B.15 and B.16
(p61); API turbulence B.13 (p60); NPD spectrum B.2.2, Eq. B.5 and B.6 (p59).
"""
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.wind import gust_spectra as gs
from digitalmodel.wind.mooring import npd_spectrum, spectrum_series
from digitalmodel.wind.sources import load_register

DOCS = Path("docs/domains/wind")


def test_register_entry_is_confirmed_with_clause():
    entry = load_register()["spectrum.api.constants"]
    assert entry.require() == {"peak_factor": 1.5, "exponent_num": 5.0, "exponent_den": 3.0, "alpha_min": 0.01,
                               "alpha_max": 0.1, "alpha_mean": 0.025, "profile_exponent": 0.125, "z_ref": 10.0}
    assert "B.14" in entry.source.cite() or "B.3.2" in entry.source.cite()


def test_api_turbulence_b13_at_10_m():
    """I(10) = 0.15 (10/20)^-0.125 (B.13, p60)."""
    assert gs.api_turbulence(10.0) == pytest.approx(0.15 * 2 ** 0.125)
    assert gs.api_turbulence(10.0) == pytest.approx(0.16358, abs=1e-5)
    with pytest.raises(ValueError):
        gs.api_turbulence(30.0)


def test_api_spectrum_hand_calculation():
    """B.14 to B.16 at U0 = 25 m/s, z = 10 m, alpha = 0.025: fp = 0.0625 Hz, sigma = 4.0894 m/s."""
    sigma = 0.15 * 2 ** 0.125 * 25.0
    fp = 0.025 * 25.0 / 10.0
    assert gs.api_spectrum(0.0, 25.0) == pytest.approx(sigma ** 2 / fp)
    assert gs.api_spectrum(0.0, 25.0) == pytest.approx(267.57, abs=0.01)
    assert gs.api_spectrum(fp, 25.0) == pytest.approx(sigma ** 2 / fp / 2.5 ** (5 / 3))
    # Profile B.10: at 20 m, U = U0 2^0.125 and fp = alpha U/20.
    u20 = 25.0 * 2 ** 0.125
    assert gs.api_spectrum(0.0, 25.0, z=20.0) == pytest.approx((0.15 * u20) ** 2 / (0.025 * u20 / 20.0))


def test_api_spectrum_integrates_to_sigma_squared():
    """Integral of B.14 over 0 to infinity is sigma^2 (B.15) for every alpha of B.16."""
    sigma2 = (0.15 * 2 ** 0.125 * 25.0) ** 2
    for alpha in (0.01, 0.025, 0.1):
        fp = alpha * 2.5
        # Substitute x = (1 + 1.5 f/fp)^(-2/3) for a smooth integrand on [0, 1].
        x = np.linspace(1e-9, 1.0, 200001)
        f = fp / 1.5 * (x ** -1.5 - 1)
        dfdx = fp / 1.5 * 1.5 * x ** -2.5
        y = gs.api_spectrum(f, 25.0, alpha=alpha) * dfdx
        integral = float(np.sum((y[1:] + y[:-1]) * np.diff(x)) / 2)  # trapezoid rule, any numpy
        assert integral == pytest.approx(sigma2, rel=1e-4)


def test_api_alpha_bounds_and_inputs():
    with pytest.raises(ValueError, match="0.01 to 0.1"):
        gs.api_spectrum(0.01, 25.0, alpha=0.2)
    with pytest.raises(ValueError):
        gs.api_spectrum(-0.01, 25.0)
    with pytest.raises(ValueError):
        gs.api_spectrum(0.01, 0.0)
    # Upper bound (alpha 0.01) holds more low-frequency energy than the lower bound (0.1).
    assert gs.api_spectrum(1 / 600, 25.0, alpha=0.01) > gs.api_spectrum(1 / 600, 25.0, alpha=0.1)


def test_npd_spectrum_hand_calculation():
    """B.5 and B.6 at 10 m, U0 = 25 m/s, f = 0.01 Hz."""
    ft = 172 * 0.01 * 2.5 ** -0.75
    expected = 320 * 2.5 ** 2 / (1 + ft ** 0.468) ** (5 / (3 * 0.468))
    assert float(npd_spectrum(0.01, 25.0)) == pytest.approx(expected)


def test_record_reproduces_the_mooring_page_record():
    """The generic builder gives the mooring page's NPD record bit for bit."""
    assert np.array_equal(gs.record(npd_spectrum, 24.8, 3), spectrum_series(24.8, 3))


def test_records_share_phases_and_hold_the_discrete_variance():
    study = gs.side_by_side()
    for name, a in study.items():
        for seed in gs.SEEDS:
            r = a["records"][seed]
            assert r.mean() == pytest.approx(gs.U0, abs=1e-9)
            assert r.std() == pytest.approx(a["std_m_s"], rel=1e-9)
    # Same phases: the two seed-0 records are strongly correlated.
    corr = np.corrcoef(study["API"]["records"][0], study["NPD"]["records"][0])[0, 1]
    assert corr > 0.5


def test_maxima_and_gust_factors_are_consistent():
    study = gs.side_by_side()
    for a in study.values():
        previous = math.inf
        for row in a["rows"]:
            assert row["average_m_s"] == pytest.approx(sum(row["maxima"]) / len(gs.SEEDS))
            assert row["largest_m_s"] == max(row["maxima"])
            assert row["gust_average"] == pytest.approx(row["average_m_s"] / gs.U0)
            assert row["average_m_s"] < previous
            previous = row["average_m_s"]
    api, npd = study["API"]["rows"], study["NPD"]["rows"]
    # Formula gust factors: API B.12 at 3 s gives 1 + 3 I; no API value above 60 s.
    assert api[0]["gust_formula"] == pytest.approx(1 + 3 * gs.api_turbulence(10.0))
    assert api[3]["gust_formula"] is None
    assert npd[3]["gust_formula"] == pytest.approx(1 + 0.41 * 0.06 * (1 + 0.043 * 25) * math.log(6))
    # The finding of the page: API the larger 3 s gust, NPD the larger 10 min mean and slow share.
    assert api[0]["gust_average"] > npd[0]["gust_average"]
    assert npd[3]["gust_average"] > api[3]["gust_average"]
    assert study["NPD"]["slow_share"] > 3 * study["API"]["slow_share"]


def test_page_text_numbers_match_the_study():
    page = (DOCS / "loads-as-pressure.md").read_text(encoding="utf-8")
    section = page.split("## API and NPD gust spectra, side by side")[1].split("\n## ")[0]
    maxima = gs.side_by_side()["API"]["rows"][0]["maxima"]
    assert f"{min(maxima):.3f} to {max(maxima):.3f} m/s" in section
    assert f"{gs.api_turbulence(10.0):.3f}" in section
    basis = (DOCS / "mooring-wind-basis.md").read_text(encoding="utf-8")
    assert "loads-as-pressure.md#api-and-npd-gust-spectra-side-by-side" in basis


def test_figures_are_small():
    for name in ("gust-spectra", "gust-records", "gust-factors"):
        assert (DOCS / "figures" / f"{name}.svg").stat().st_size < 200_000
