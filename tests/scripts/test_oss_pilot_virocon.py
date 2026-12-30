"""virocon contour pilot (scripts/oss_pilots/virocon_contour_crosscheck.py).

Skips when virocon is absent; virocon is an optional cross-check, never a
dependency. Comparators:

* IFORM radius for 100 years of 3-hour sea states: Phi^-1(1 - 3 / 876 600)
  = 4.498464 (Haselsteiner et al. 2021, Table 1).
* Same model, same alpha: virocon IFORM and ``iform_contour_hs_tp`` are two
  implementations of one Rosenblatt mapping, so they must agree to round-off.
* ISORM and highest-density contours enclose total probability 1 - alpha, so
  their largest Hs exceeds the IFORM value by construction.
"""

from __future__ import annotations

import importlib.util
import sys
import warnings
from pathlib import Path

import numpy as np
import pytest

with warnings.catch_warnings():
    warnings.simplefilter("ignore", SyntaxWarning)
    pytest.importorskip("virocon")

_PATH = (
    Path(__file__).resolve().parents[2]
    / "scripts"
    / "oss_pilots"
    / "virocon_contour_crosscheck.py"
)
_spec = importlib.util.spec_from_file_location("virocon_contour_crosscheck", _PATH)
pilot = importlib.util.module_from_spec(_spec)
sys.modules.setdefault("virocon_contour_crosscheck", pilot)
_spec.loader.exec_module(pilot)


def test_iform_matches_repository_to_round_off():
    r = pilot.implementation_check()
    assert r["beta_virocon"] == pytest.approx(4.498464, abs=5e-7)
    assert r["beta_virocon"] == pytest.approx(r["beta_ours"], rel=1e-12)
    assert r["max_rel_hs"] < 1e-9
    assert r["max_rel_tp"] < 1e-9
    assert r["hs_max"] == pytest.approx(12.708, abs=5e-4)


def test_total_exceedance_contours_are_larger():
    rows = {r["method"]: r for r in pilot.method_spread(include_hdc=False)}
    assert rows["ISORM"]["hs_max"] > 1.10 * rows["IFORM"]["hs_max"]
    assert rows["ISORM"]["hs_max"] == pytest.approx(14.440, abs=5e-3)


@pytest.mark.slow
def test_highest_density_between_iform_and_isorm():
    rows = {r["method"]: r for r in pilot.method_spread(include_hdc=True)}
    assert (
        rows["IFORM"]["hs_max"]
        < rows["highest density"]["hs_max"]
        < rows["ISORM"]["hs_max"]
    )


@pytest.mark.parametrize("method", ["MoM", "mle"])
def test_fitted_model_recovers_known_contour(method):
    """20 years of seeded 3-hour sea states: contour extremes within 1.5 %."""
    f = pilot.fit_recovery(method)
    assert f["hs_max_fit"] == pytest.approx(f["hs_max_true"], rel=0.015)
    assert f["tp_max_fit"] == pytest.approx(f["tp_max_true"], rel=0.015)


@pytest.mark.parametrize("method,peak", [("MoM", 12.575), ("mle", 12.654)])
def test_adapter_fit_recovery(method, peak):
    from digitalmodel.hydrodynamics.virocon_contours import fit_hs_tp_joint_model

    model = fit_hs_tp_joint_model(*pilot.synthetic_sample().T, weibull_method=method)
    hs, tp = pilot.ours(*model)
    assert hs.max() == pytest.approx(peak, abs=5e-4)
    assert tp.max() == pytest.approx(pilot.fit_recovery(method)["tp_max_fit"], rel=1e-9)


@pytest.mark.parametrize("method,peak", [("IFORM", 12.708), ("ISORM", 14.440),
                                         ("highest_density", 13.936)])
def test_adapter_contour_against_pilot(method, peak):
    from digitalmodel.hydrodynamics.virocon_contours import contour_hs_tp

    result = contour_hs_tp(np.int32(100), pilot.HS_WEIBULL, pilot.TP_LOGNORMAL, method=method)
    assert result.alpha == pytest.approx(pilot.alpha())
    assert result.exceedance == ("marginal" if method == "IFORM" else "total")
    assert result.hs.max() == pytest.approx(peak, abs=5e-4)
    if method == "highest_density":
        # Compare both axes against virocon with the same deterministic limits.
        radius = pilot.stats.norm.isf(0.04 * pilot.alpha())
        limits = [(0, x.max()) for x in pilot.iform_contour_hs_tp(
            radius, pilot.HS_WEIBULL, pilot.TP_LOGNORMAL)]
        hdc = pilot._virocon().HighestDensityContour(pilot.known_model(), pilot.alpha(), limits)
        # Boundary order differs and grid spacing can vary by round-off.
        # Sort whole pairs so a missing, repeated or misplaced cell still fails.
        actual = sorted(zip(result.hs, result.tp, strict=True))
        expected = sorted(map(tuple, hdc.coordinates))
        np.testing.assert_allclose(actual, expected, rtol=1e-12, equal_nan=False)
    else:
        cls = getattr(pilot._virocon(), method + "Contour")
        xy = cls(pilot.known_model(), pilot.alpha(), n_points=72).coordinates
        assert result.hs[0] == result.hs[-1] and result.tp[0] == result.tp[-1]
        np.testing.assert_allclose(np.c_[result.hs[:-1], result.tp[:-1]], xy, rtol=1e-9)


def test_adapter_domains():
    from digitalmodel.hydrodynamics.virocon_contours import contour_hs_tp, fit_hs_tp_joint_model

    hs, tp = pilot.HS_WEIBULL, pilot.TP_LOGNORMAL
    h, t = pilot.synthetic_sample(years=1).T.tolist()
    for bad in (True, np.bool_(False), np.ma.masked, None, np.nan, np.inf,
                np.datetime64("NaT"), np.timedelta64(1, "s"), 1j, "1"):
        for args in [([bad, *h[1:]], t), (h, [*t[:-1], bad]), (h, [bad] * len(t))]:
            with pytest.raises((TypeError, ValueError)):
                fit_hs_tp_joint_model(*args)
        for args in [(bad, hs, tp), (100, (*hs[:2], bad), tp),
                     (100, hs, ((bad, 1, 1), tp[1])), (100, hs, tp, bad)]:
            with pytest.raises((TypeError, ValueError)):
                contour_hs_tp(*args)
    for args in [([], []), ([1, 2], [3]), ([1], [0]), ([[1]], [[3]])]:
        with pytest.raises(ValueError):
            fit_hs_tp_joint_model(*args)
    with pytest.raises(ValueError):
        fit_hs_tp_joint_model(h, t, weibull_method="unknown")
    with pytest.raises(ValueError):
        contour_hs_tp(100, hs, tp, method="unknown")
    assert contour_hs_tp(sum([0.1] * 10), hs, tp, 4383).alpha == 0.5
    with pytest.raises(ValueError):
        contour_hs_tp(1, hs, tp, 4384)
    heights = np.repeat([0, 0.5, sum([0.1] * 10)], 50)
    periods = np.tile(np.arange(1, 51, dtype=np.int32), 3)
    assert fit_hs_tp_joint_model(heights, periods)[0][0] > 0
    with pytest.raises(ValueError, match="intervals"):
        fit_hs_tp_joint_model(heights[:-1], periods[:-1])
