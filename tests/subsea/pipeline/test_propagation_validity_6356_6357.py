"""Propagation pressure validity flags (issues #6356 and #6357).

Pipe of the issues: D 0.3239 m, SMYS 450 MPa, seamless, E 207 GPa, nu 0.3.

DNV-OS-F101 (2013) Sec. 5 D500 states Eq. 5.16 for 15 < D/t2 < 45, and its
guidance (2005 Sec. 5 D510; 2013 D500 Guidance note 1) has p_c > p_init > p_pr.

Hand values (#6356, D/t 6, f_y = 0.96 x 450 = 432 MPa, f0 0.005):
    p_pr = 35 x 432 x 6^-2.5 = 171.4643 MPa
    p_el = 2 x 207,000 / 0.91 / 216 = 2,106.23 MPa, p_p = 2 x 432 / 6 = 144.0 MPa
    p_c, root of (p - p_el)(p^2 - p_p^2) = p p_el p_p f0 D/t, = 141.7028 MPa

Hand values (#6357, API RP 1111 forms, D/t 5):
    p_p = 24 x 450 x 5^-2.4 = 226.932 MPa
    p_y = 2 x 450 / 5 = 180.0 MPa, p_e = 2 x 207,000 / 0.91 / 125 = 3,639.56 MPa
    p_c = p_y p_e / sqrt(p_y^2 + p_e^2) = 179.780 MPa
    and at D/t 6: p_p = 24 x 450 x 6^-2.4 = 146.508 MPa < p_c = 149.621 MPa.
"""

from __future__ import annotations

import warnings

import pytest

from digitalmodel.code_checks import dnv_os_f101 as cc
from digitalmodel.code_checks.dnv_os_f101 import PropagationValidityWarning
from digitalmodel.structural.analysis.wall_thickness import (
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial as WallMaterial,
)
from digitalmodel.structural.analysis.wall_thickness_codes.dnv_st_f101 import (
    DnvStF101Strategy,
)
from digitalmodel.subsea.pipeline import pipeline_pressure as pp
from digitalmodel.subsea.pipeline import pipeline_pressure_dnv as pdnv

D = 0.3239
SMYS = 450.0
FY = 0.96 * SMYS
MAT = pp.PipeMaterial(name="SMYS450", SMYS=SMYS, SMTS=535.0)


# ---------------------------------------------------------------------------
# #6356: DNV Eq. 5.16 outside 15 < D/t2 < 45, and above p_c below D/t 6.82
# ---------------------------------------------------------------------------


def test_6356_dnv_hand_values_unchanged_and_warned():
    t = D / 6.0
    with pytest.warns(PropagationValidityWarning, match="15 < D/t2 < 45"):
        p_pr = cc.propagation_pressure(D, t, FY, 1.0)
    assert p_pr == pytest.approx(171.4643, abs=5e-4)
    p_c = cc.collapse_pressure(D, t, FY, 207000.0, 0.005, 0.3, 1.0)
    assert p_c == pytest.approx(141.7028, abs=5e-4)


@pytest.mark.parametrize(
    ("d_over_t", "in_range"),
    [
        (6.0, False),
        (15.0, False),
        (15.01, True),
        (27.0, True),
        (44.99, True),
        (45.0, False),
        (60.0, False),
    ],
)
def test_6356_propagation_check_carries_range_flag(d_over_t, in_range):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", PropagationValidityWarning)
        res = cc.propagation_check(1.0, D, D / d_over_t, FY)
    assert res.d_over_t == pytest.approx(d_over_t)
    assert res.d_over_t_in_range is in_range
    assert cc.propagation_d_over_t_in_range(D, D / d_over_t) is in_range


def test_6356_in_range_gives_no_warning():
    with warnings.catch_warnings():
        warnings.simplefilter("error", PropagationValidityWarning)
        cc.propagation_pressure(D, D / 27.0, FY, 1.0)


def test_6356_dnv_check_flags_extrapolated_p_pr_above_collapse():
    with pytest.warns(PropagationValidityWarning):
        res = pdnv.dnv_propagating_buckle_check(depth=100.0, D=D, t=D / 6.0, mat=MAT)
    assert res["p_pr"] == pytest.approx(171.4643, abs=5e-4)
    assert res["p_c"] == pytest.approx(141.7028, abs=5e-4)
    assert res["D_over_t"] == pytest.approx(6.0)
    assert res["D_over_t_in_range"] is False
    assert res["p_pr_above_collapse"] is True
    assert "extrapolated" in res["validity"]


def test_6356_dnv_check_in_range_is_unflagged():
    res = pdnv.dnv_propagating_buckle_check(depth=100.0, D=D, t=D / 27.0, mat=MAT)
    assert res["D_over_t_in_range"] is True
    assert res["p_pr_above_collapse"] is False
    assert res["validity"] == "in_range"
    # p_pr = 35 x 432 x 27^-2.5 = 3.99156 MPa (unchanged by the flags).
    assert res["p_pr"] == pytest.approx(3.99156, abs=5e-5)


def test_6356_wall_thickness_strategy_flags_extrapolated_p_pr():
    geom = PipeGeometry(outer_diameter=D, wall_thickness=D / 6.0)
    mat = WallMaterial(grade="SMYS450", smys=SMYS * 1e6, smts=535.0e6)
    loads = DesignLoads(internal_pressure=0.0, external_pressure=1.0e6)
    with pytest.warns(PropagationValidityWarning):
        _, details = DnvStF101Strategy()._check_propagation_buckling(
            geom, mat, loads, DesignFactors()
        )
    assert details["p_pr"] == pytest.approx(171.4643e6, rel=5e-6)
    assert details["p_c"] == pytest.approx(141.7028e6, rel=5e-6)
    assert details["D_over_t2"] == pytest.approx(6.0)
    assert details["D_over_t2_in_range"] is False
    assert details["p_pr_above_collapse"] is True


# ---------------------------------------------------------------------------
# #6357: API RP 1111 p_p above api_collapse_pressure below D/t 5.9
# ---------------------------------------------------------------------------


def test_6357_api_hand_values_unchanged_and_warned():
    t = D / 5.0
    with pytest.warns(PropagationValidityWarning, match="p_c > p_p"):
        p_p = pp.api_propagating_buckle_pressure(D, t, SMYS)
    assert p_p == pytest.approx(226.932, abs=5e-4)
    assert pp.api_collapse_pressure(D, t, SMYS) == pytest.approx(179.780, abs=5e-4)
    assert pp.api_propagating_buckle_above_collapse(D, t, SMYS) is True


def test_6357_api_check_flags_p_p_above_collapse():
    with pytest.warns(PropagationValidityWarning):
        res = pp.api_propagating_buckle_check(depth=100.0, D=D, t=D / 5.0, SMYS=SMYS)
    assert res["p_p"] == pytest.approx(226.932, abs=5e-4)
    assert res["p_c"] == pytest.approx(179.780, abs=5e-4)
    assert res["p_p_above_collapse"] is True
    assert "extrapolated" in res["validity"]


def test_6357_api_below_collapse_is_unflagged():
    t = D / 6.0
    with warnings.catch_warnings():
        warnings.simplefilter("error", PropagationValidityWarning)
        res = pp.api_propagating_buckle_check(depth=100.0, D=D, t=t, SMYS=SMYS)
    assert res["p_p"] == pytest.approx(146.508, abs=5e-4)
    assert res["p_c"] == pytest.approx(149.621, abs=5e-4)
    assert res["p_p_above_collapse"] is False
    assert res["validity"] == "in_range"
    assert pp.api_propagating_buckle_above_collapse(D, t, SMYS) is False
