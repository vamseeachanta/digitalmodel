"""FFS Level 2 LML: t_c basis named, lower RSF of t_min and t_rd - FCA (#5415, PRO-121)."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment.level2_engine import Level2Engine


def _grid():
    g = np.full((6, 6), 0.50)
    g[2, 3] = 0.12
    return pd.DataFrame(g)


def _engine(**kw):
    return Level2Engine("LML", 12.75, 0.50, 0.17, 0.9, row_spacing_in=1.0, **kw)


def test_wall_outside_the_flaw_governs_and_is_named():
    # Main used t_c = t_min = 0.17 in: Rt = 0.706 and RSF 0.942 (ACCEPT) for a
    # 1 in pit at 0.12 in in a 0.50 in wall. With t_c = t_rd = 0.50 in: Rt = 0.24.
    engine = _engine()
    result = engine.evaluate(_grid())
    mt = result["folias_factor"]
    expected = 0.24 / (1 - (1 - 0.24) / mt)
    assert result["t_c_basis"] == "t_rd - FCA"
    assert result["t_c_in"] == pytest.approx(0.50)
    assert result["rsf"] == pytest.approx(expected, rel=1e-12)
    assert result["rsf_by_t_c_basis"]["t_min"] == pytest.approx(
        (0.12 / 0.17) / (1 - (1 - 0.12 / 0.17) / mt), rel=1e-12)
    assert result["verdict"] == "FAIL_LEVEL_2"
    assert "not held in this repository" in result["t_c_basis_note"]


def test_future_corrosion_allowance_is_taken_from_both_walls():
    result = _engine(fca_in=0.02).evaluate(_grid())
    mt = result["folias_factor"]
    rt = (0.12 - 0.02) / (0.50 - 0.02)
    assert result["t_c_in"] == pytest.approx(0.48)
    assert result["rsf"] == pytest.approx(rt / (1 - (1 - rt) / mt), rel=1e-12)


def test_t_min_governs_when_it_gives_the_lower_rsf():
    # Remote wall below t_min: the t_min basis is the more conservative one.
    g = np.full((6, 6), 0.16)
    g[2, 3] = 0.10
    result = Level2Engine("LML", 12.75, 0.50, 0.17, 0.9, row_spacing_in=1.0).evaluate(
        pd.DataFrame(g))
    assert result["t_c_basis"] == "t_min"


@pytest.mark.parametrize("fca", [0.04, 0.06, 0.10])
def test_more_corrosion_allowance_never_raises_rsf_through_the_coordinator(fca):
    # Codex review on #5453: with the grid pre-deducted, FCA 0.06 in emptied the
    # remote region and RSF rose from 0.898 to 1.000.
    from digitalmodel.asset_integrity.assessment.ffs_coordinator import (
        FFSComponent, assess_component,
    )

    g = np.full((6, 6), 0.50)
    g[2, 3] = 0.30
    def rsf(allowance):
        component = FFSComponent(
            component_id="L", design_code="B31.8", nominal_od_in=12.75,
            nominal_wt_in=0.50, design_pressure_psi=1000.0, smys_psi=52_000.0,
            corrosion_rate_in_per_yr=0.005, rsf_a=0.90, fca_in=allowance,
        )
        return assess_component(component, g.copy(), row_spacing_in=1.0).rsf
    assert rsf(fca) <= rsf(fca - 0.02) + 1e-12
    assert rsf(fca) < 0.95
