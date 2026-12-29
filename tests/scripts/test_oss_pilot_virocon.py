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
