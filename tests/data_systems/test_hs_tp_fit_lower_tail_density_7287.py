"""Hs density at the log-normal lower-tail join (#7287).

Below the join probability p the tail is
``Hs(u) = eta exp(s (Phi^-1(u) - Phi^-1(p)))``, so its distribution function is
``F(h) = Phi(Phi^-1(p) + ln(h / eta) / s)`` and its density just below eta is
``phi(Phi^-1(p)) / (s eta)``. The 3-parameter Weibull density just above eta
is ``(k / scale) t**(k - 1) (1 - p)`` with ``t = (eta - location) / scale``.
The comparators are these closed forms, recomputed here with ``math`` only,
and a finite-difference density of the model's own quantile function. No
published lower-tail coefficient set for these buoys and years is held.
"""
import math
from statistics import NormalDist

import pytest

from digitalmodel.parametrics.case_spec import CaseSpecError, hs_tp_conditional_quantile
from digitalmodel.parametrics.hs_tp_fit import fit_wave_scatter_row

HS, TP = "environment.wave.hs_m", "environment.wave.tp_s"
ROWS = ("ndbc-44008-2019-2023", "ndbc-42002-2019-2023", "ndbc-44008-2015-2018")
ND = NormalDist()


def _fit(row, join=0.5, **kw):
    return fit_wave_scatter_row(row, hs_path=HS, tp_path=TP,
                                lower_tail_join_probability=join, **kw)


def _densities(hs):
    """Tail density just below and Weibull density just above the join (math only)."""
    tail = hs["lower_tail"]
    p, eta, s = tail["join_probability"], tail["join_hs_m"], tail["sigma_ln"]
    k, scale, loc = hs["shape"], hs["scale"], hs["location"]
    t = (eta - loc) / scale
    weibull = (k / scale) * t ** (k - 1) * (1 - p)
    lognormal = ND.pdf(ND.inv_cdf(p)) / (s * eta)
    return lognormal, weibull


def _model_density(model, u, du=1e-7):
    """Density from the model's quantile function: f = du / dHs."""
    lo = hs_tp_conditional_quantile(model, u - du, 0.5)[0]
    hi = hs_tp_conditional_quantile(model, u + du, 0.5)[0]
    return 2 * du / (hi - lo)


@pytest.mark.parametrize("row", ROWS)
def test_record_slope_reports_the_density_ratio_at_the_join(row):
    fit = _fit(row)
    tail = fit["model"]["hs"]["lower_tail"]
    lognormal, weibull = _densities(fit["model"]["hs"])
    assert tail["slope_basis"] == "record"
    assert tail["density_ratio_at_join"] == pytest.approx(lognormal / weibull, rel=1e-12)
    jump = [item for item in fit["diagnostics"]["not_established"]
            if "density" in item and "join" in item]
    assert len(jump) == 1 and f"{tail['density_ratio_at_join']:.3f}" in jump[0]


@pytest.mark.parametrize("row", ROWS)
def test_density_slope_makes_the_density_continuous_at_the_join(row):
    fit = _fit(row, lower_tail_slope="density")
    model = fit["model"]
    tail = model["hs"]["lower_tail"]
    lognormal, weibull = _densities(model["hs"])
    assert tail["slope_basis"] == "density"
    assert lognormal == pytest.approx(weibull, rel=1e-12)
    assert tail["density_ratio_at_join"] == pytest.approx(1.0, rel=1e-12)
    p = tail["join_probability"]
    below, above = _model_density(model, p - 1e-4), _model_density(model, p + 1e-4)
    assert below == pytest.approx(above, rel=1e-3)
    # The distribution function stays continuous; the Weibull body is unchanged.
    assert hs_tp_conditional_quantile(model, p - 1e-9, 0.5)[0] == pytest.approx(
        tail["join_hs_m"], rel=1e-6)
    plain = fit_wave_scatter_row(row, hs_path=HS, tp_path=TP)
    for u in (0.5, 0.9, 0.99):
        assert hs_tp_conditional_quantile(model, u, 0.5)[0] == pytest.approx(
            hs_tp_conditional_quantile(plain["model"], u, 0.5)[0], rel=1e-12)


def test_density_slope_closed_form_with_math_only():
    hs = _fit("ndbc-44008-2019-2023", lower_tail_slope="density")["model"]["hs"]
    tail = hs["lower_tail"]
    p, eta = tail["join_probability"], tail["join_hs_m"]
    t = (eta - hs["location"]) / hs["scale"]
    weibull = (hs["shape"] / hs["scale"]) * t ** (hs["shape"] - 1) * (1 - p)
    assert tail["sigma_ln"] == pytest.approx(ND.pdf(ND.inv_cdf(p)) / (eta * weibull), rel=1e-12)


def test_density_slope_states_that_the_tail_is_not_fitted_to_the_record():
    diag = _fit("ndbc-44008-2019-2023", lower_tail_slope="density")["diagnostics"]
    assert diag["lower_tail_slope"] == "density"
    assert any("record" in item and "lower-tail" in item for item in diag["not_established"])
    assert not any("density jumps" in item for item in diag["not_established"])


@pytest.mark.parametrize("basis", ["slope", "", None, 1, "Density"])
def test_bad_slope_basis_is_refused(basis):
    with pytest.raises(CaseSpecError, match="lower_tail_slope"):
        _fit("ndbc-44008-2019-2023", lower_tail_slope=basis)
