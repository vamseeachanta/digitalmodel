# ABOUTME: Tests for 2D river-bottom effective-area projection (max / area-
# ABOUTME: weighted) onto the validated 1D RSTRENG engine — golden hand-calcs.
"""Tests for digitalmodel.asset_integrity.rstreng_2d.

Golden values (vetted, independently reproduced):
  D=24 in, t=0.5 in, X52 (SMYS=52000); x=[0,2,4,6,8] in; 3 circumferential
  columns; depths/in station1=[.10,.20,.05], station2=[.15,.30,.10],
  station3=[.05,.25,0] (zeros at x=0 and x=8).
  intact flow-stress pressure = 2*flow*t/D, flow=62000 -> 2583.3 psi.
  MAX  : d_eff=[0,.20,.30,.25,0] -> seg(1,4), L=6, A_eff=1.30, ar=0.4333,
         M=1.6888 -> pf=1969.2 psi (RSF=0.7623, safe@1.39=1416.7).
  AREA : d_eff=[0,.1167,.1833,.10,0] -> seg(0,4), L=8, ar=0.2000, z=5.333,
         M=2.0617 -> pf=2288.7 psi (RSF=0.8859, safe=1646.5) ~16% > MAX.
"""

from dataclasses import asdict
import json

import numpy as np
import pytest

from digitalmodel.asset_integrity.corroded_pipe import CorrodedPipeResult
from digitalmodel.asset_integrity.rstreng_2d import (
    DEFAULT_SAFETY_FACTOR,
    PROJECTION_AREA_WEIGHTED,
    PROJECTION_MAX,
    RiverBottom2DResult,
    project_grid,
    rstreng_2d_river_bottom,
)

D, T, SMYS = 24.0, 0.5, 52_000.0
X = [0.0, 2.0, 4.0, 6.0, 8.0]
# Grid d[a][c]: row = axial station, col = circumferential measurement.
GRID = [
    [0.00, 0.00, 0.00],  # x=0
    [0.10, 0.20, 0.05],  # x=2  (station1)
    [0.15, 0.30, 0.10],  # x=4  (station2)
    [0.05, 0.25, 0.00],  # x=6  (station3)
    [0.00, 0.00, 0.00],  # x=8
]
INTACT = 2583.3


# --- projection layer ------------------------------------------------------
def test_project_max_profile():
    d_eff = project_grid(GRID, T, projection=PROJECTION_MAX)
    assert list(d_eff) == pytest.approx([0.0, 0.20, 0.30, 0.25, 0.0])


def test_project_area_weighted_is_circ_mean():
    d_eff = project_grid(GRID, T, projection=PROJECTION_AREA_WEIGHTED)
    assert list(d_eff) == pytest.approx([0.0, 0.35 / 3, 0.55 / 3, 0.10, 0.0], rel=1e-6)


def test_area_weighted_equal_circ_weights_match_mean():
    # explicit equal arc widths must equal the implicit (None) mean
    d_default = project_grid(GRID, T, projection=PROJECTION_AREA_WEIGHTED)
    d_explicit = project_grid(
        GRID,
        T,
        projection=PROJECTION_AREA_WEIGHTED,
        circ_weights=[2.0, 2.0, 2.0],
    )
    assert list(d_explicit) == pytest.approx(list(d_default), rel=1e-12)


# --- golden: MAX projection ------------------------------------------------
def test_max_projection_golden():
    r = rstreng_2d_river_bottom(D, T, X, GRID, SMYS, projection=PROJECTION_MAX)
    assert isinstance(r, RiverBottom2DResult)
    assert isinstance(r.result, CorrodedPipeResult)
    assert r.projection_rule == "max"
    assert r.d_eff_in == pytest.approx([0.0, 0.20, 0.30, 0.25, 0.0])
    assert r.governing_segment == (1, 4)
    assert r.result.details["critical_length_in"] == pytest.approx(6.0)
    assert r.result.area_ratio == pytest.approx(0.4333, rel=1e-3)
    assert r.result.folias_factor == pytest.approx(1.6888, rel=1e-3)
    assert r.intact_pressure_psi == pytest.approx(INTACT, rel=1e-4)
    assert r.failure_pressure_psi == pytest.approx(1969.2, rel=2e-3)
    assert r.rsf == pytest.approx(0.7623, rel=2e-3)
    assert r.safe_pressure_psi == pytest.approx(1416.7, rel=2e-3)
    assert r.within_applicability is True


def test_max_is_default_projection():
    r_default = rstreng_2d_river_bottom(D, T, X, GRID, SMYS)
    assert r_default.projection_rule == "max"
    assert r_default.failure_pressure_psi == pytest.approx(1969.2, rel=2e-3)


# --- golden: AREA-WEIGHTED projection --------------------------------------
def test_area_weighted_projection_golden():
    r = rstreng_2d_river_bottom(
        D, T, X, GRID, SMYS, projection=PROJECTION_AREA_WEIGHTED
    )
    assert r.projection_rule == "area_weighted"
    assert r.d_eff_in == pytest.approx([0.0, 0.35 / 3, 0.55 / 3, 0.10, 0.0], rel=1e-6)
    assert r.governing_segment == (0, 4)
    assert r.result.details["critical_length_in"] == pytest.approx(8.0)
    assert r.result.area_ratio == pytest.approx(0.2000, rel=1e-3)
    # intermediate z = L^2/(D*t) = 64/12 = 5.333 (NOT 4.0)
    z = 8.0**2 / (D * T)
    assert z == pytest.approx(5.3333, rel=1e-4)
    assert r.result.folias_factor == pytest.approx(2.0617, rel=1e-3)
    assert r.failure_pressure_psi == pytest.approx(2288.7, rel=2e-3)
    assert r.rsf == pytest.approx(0.8859, rel=2e-3)
    assert r.safe_pressure_psi == pytest.approx(1646.5, rel=2e-3)
    assert r.details["affected_width"] == pytest.approx(3.0)


def test_area_weighted_less_conservative_than_max():
    r_max = rstreng_2d_river_bottom(D, T, X, GRID, SMYS, projection="max")
    r_area = rstreng_2d_river_bottom(D, T, X, GRID, SMYS, projection="area_weighted")
    # area-weighted predicts a HIGHER (less conservative) burst pressure
    assert r_area.failure_pressure_psi > r_max.failure_pressure_psi
    ratio = r_area.failure_pressure_psi / r_max.failure_pressure_psi
    assert ratio == pytest.approx(1.16, abs=0.02)


# --- result surfacing + applicability --------------------------------------
def test_intact_pressure_formula():
    r = rstreng_2d_river_bottom(D, T, X, GRID, SMYS)
    flow = SMYS + 10_000.0
    assert r.intact_pressure_psi == pytest.approx(2.0 * flow * T / D, rel=1e-9)
    assert r.result.flow_stress_psi == pytest.approx(62_000.0)


def test_maop_acceptance_flag_passthrough():
    r = rstreng_2d_river_bottom(D, T, X, GRID, SMYS, maop_psi=1000.0)
    # safe@1.39 = 1416.7 >= 1000 -> acceptable
    assert r.result.acceptable is True
    r2 = rstreng_2d_river_bottom(D, T, X, GRID, SMYS, maop_psi=2000.0)
    assert r2.result.acceptable is False


def test_deep_grid_flags_outside_applicability():
    deep = [
        [0.0, 0.0, 0.0],
        [0.30, 0.45, 0.20],  # 0.45/0.5 = 0.90 > 0.80
        [0.10, 0.20, 0.05],
        [0.0, 0.0, 0.0],
    ]
    r = rstreng_2d_river_bottom(D, T, [0.0, 2.0, 4.0, 6.0], deep, SMYS)
    assert r.within_applicability is False
    assert r.details["max_d_over_t"] == pytest.approx(0.90, rel=1e-6)


def test_default_safety_factor_value():
    assert DEFAULT_SAFETY_FACTOR == 1.39


# --- validation / errors ---------------------------------------------------
def test_zero_bore_has_no_pressure_rating():
    # OD - 2t = 1 - 2(0.5) = 0 in, even with no recorded loss.
    with pytest.raises(ValueError, match="diameter"):
        rstreng_2d_river_bottom(1, T, [0, 1], [[0], [0]], SMYS, maop_psi=1000)


@pytest.mark.parametrize("wall", [None, 0, True, np.nan])
def test_projection_needs_a_positive_wall(wall):
    with pytest.raises(ValueError, match="t "):
        project_grid([[0], [0]], wall)


@pytest.mark.parametrize("x,grid", [
    ([0, True], [[0.2], [0.2]]),
    ([0, 1], [[False], [0.0]]),
    ([0, 1], [["0"], [0.1]]),
    ([0, 1], np.ma.array([[0], [0.1]], mask=[[True], [False]])),
])
def test_profile_refuses_coerced_measurements(x, grid):
    with pytest.raises(ValueError, match="depth_grid|axial_positions_in"):
        rstreng_2d_river_bottom(12, T, x, grid, SMYS, maop_psi=1000)


def test_projection_rejects_missing_depth():
    with pytest.raises(ValueError, match="depth_grid"):
        project_grid([[None], [0.1]], T)


@pytest.mark.parametrize("invalid", [True, None])
def test_projection_needs_measured_arc_widths(invalid):
    grid = [[0, 0.2], [0.1, 0.3]]
    with pytest.raises(ValueError, match="circ_weights"):
        project_grid(grid, T, projection="area_weighted", circ_weights=[invalid, 2])
    # (0 + 3 * .2) / 4 and (.1 + 3 * .3) / 4 in.
    profile = project_grid(grid, T, projection="area_weighted", circ_weights=[1, 3])
    assert profile == pytest.approx([0.15, 0.25])


def test_unknown_projection_raises():
    with pytest.raises(ValueError, match="projection"):
        rstreng_2d_river_bottom(D, T, X, GRID, SMYS, projection="median")


def test_axial_length_mismatch_raises():
    with pytest.raises(ValueError, match="number of grid rows"):
        rstreng_2d_river_bottom(D, T, [0.0, 2.0, 4.0], GRID, SMYS)


def test_depth_exceeds_wall_raises():
    bad = [[0.0, 0.0, 0.0], [0.10, 0.60, 0.05], [0.0, 0.0, 0.0]]
    with pytest.raises(ValueError, match=r"\[0, t"):
        rstreng_2d_river_bottom(D, T, [0.0, 2.0, 4.0], bad, SMYS)


def test_bad_circ_weights_length_raises():
    with pytest.raises(ValueError, match="circ_weights"):
        project_grid(
            GRID,
            T,
            projection=PROJECTION_AREA_WEIGHTED,
            circ_weights=[1.0, 1.0],
        )


def test_no_pandas_pure_numpy():
    # guard: projection returns a numpy array, not a pandas object
    d_eff = project_grid(GRID, T)
    assert isinstance(d_eff, np.ndarray)


@pytest.mark.parametrize("projection", [PROJECTION_MAX, PROJECTION_AREA_WEIGHTED])
@pytest.mark.parametrize("weights", [None, [1.0, 3.0]])
def test_raw_pit_qualification_survives_projection(projection, weights):
    """Synthetic reproduction from issue #2335 (2026).

    Hand calculation: raw d/t = .475/.5 = .95. Equal weights give
    (.475+.025)/2 = .25 in, d/t = .50; weights [1,3] give
    (.475+3*.025)/4 = .1375 in, d/t = .275. MAX gives .475 in.
    All raw cases exceed the existing depth envelope documented in
    docs/domains/rstreng-2d-validation-2026-06-29.md, Purpose/Result surface
    (2026; ASME B31G-2012 basis). Projected weighted cases stay inside it.
    """
    r = rstreng_2d_river_bottom(
        D, T, [0.0, 8.0], [[0.475, 0.025]] * 2, SMYS,
        projection=projection, circ_weights=weights,
    )
    weighted = projection == PROJECTION_AREA_WEIGHTED
    expected_depth = (0.25 if weights is None else 0.1375) if weighted else 0.475
    assert r.d_eff_in == pytest.approx([expected_depth, expected_depth])
    assert r.within_applicability is weighted  # legacy projected-profile flag
    assert r.projected_profile_applicability is r.result.applicability
    assert r.projected_profile_applicability.ok is weighted
    assert r.raw_grid_applicability.ok is False
    assert r.details["raw_max_d_over_t"] == pytest.approx(0.95)
    assert r.details["max_d_over_t"] == pytest.approx(expected_depth / T)
    assert r.screening_eligible is False
    assert r.applicability.ok is False
    assert "RSTRENG_2D_RAW_DEPTH_OUTSIDE_APPLICABILITY" in r.applicability.flags
    assert r.sensitivity_only is weighted


@pytest.mark.parametrize("projection", [PROJECTION_MAX, PROJECTION_AREA_WEIGHTED])
def test_small_weight_deep_pit_remains_ineligible(projection):
    """Issue #2335 synthetic columns with positive arc widths [1, 63].

    Hand calculation: (.475 + 63*.025)/64 in is the weighted depth;
    MAX retains .475 in and raw d/t = .475/.5 = .95 for both rules.
    Depth qualification and sensitivity-only purpose follow
    docs/domains/rstreng-2d-validation-2026-06-29.md, Purpose/Result surface
    and AREA-WEIGHTED Caveat (2026; ASME B31G-2012 basis).
    """
    r = rstreng_2d_river_bottom(
        D, T, [X[0], X[-1]], [[0.475, 0.025]] * 2, SMYS,
        projection=projection, circ_weights=[1.0, 63.0],
    )
    weighted = projection == PROJECTION_AREA_WEIGHTED
    expected_depth = (0.475 + 63.0 * 0.025) / 64.0 if weighted else 0.475
    assert r.d_eff_in == pytest.approx([expected_depth, expected_depth])
    assert r.details["max_d_over_t"] == pytest.approx(expected_depth / T)
    assert r.details["raw_max_d_over_t"] == pytest.approx(0.95)
    assert r.within_applicability is weighted
    assert r.projected_profile_applicability is r.result.applicability
    assert r.projected_profile_applicability.ok is weighted
    assert r.raw_grid_applicability.ok is False
    assert r.screening_eligible is False
    assert r.applicability.ok is False
    assert "RSTRENG_2D_RAW_DEPTH_OUTSIDE_APPLICABILITY" in r.applicability.flags
    assert r.sensitivity_only is weighted
    assert ("RSTRENG_2D_SENSITIVITY_ONLY" in r.applicability.flags) is weighted
    if weighted:
        assert r.details["affected_width"] == pytest.approx(64.0)


@pytest.mark.parametrize("weights", [[0.0, 63.0], [1.0, 0.0], [0.0, 0.0]])
def test_zero_arc_width_rejected(weights):
    """Issue #2335: zeroing either [1, 63] width cannot drop a measurement.

    The synthetic .475/.025 in columns are retained at both axial stations.
    Zero is the rejected boundary of project_grid's positive-width contract,
    including a zero total width; the deep column cannot be excluded.
    """
    grid = [[0.475, 0.025]] * 2
    with pytest.raises(ValueError, match=r"circ_weights \(arc widths\) must be > 0"):
        project_grid(grid, T, projection=PROJECTION_AREA_WEIGHTED, circ_weights=weights)
    with pytest.raises(ValueError, match=r"circ_weights \(arc widths\) must be > 0"):
        rstreng_2d_river_bottom(
            D, T, [X[0], X[-1]], grid, SMYS,
            projection=PROJECTION_AREA_WEIGHTED, circ_weights=weights,
        )


@pytest.mark.parametrize("projection", [PROJECTION_MAX, PROJECTION_AREA_WEIGHTED])
def test_weighted_column_permutation_keeps_raw_qualification(projection):
    """Issue #2335: reverse both measured columns and their [1, 63] widths.

    Independently, (.475 + 63*.025)/64 = (63*.025 + .475)/64 in;
    MAX and raw d/t remain .475 in and .475/.5 = .95 respectively.
    Qualification follows the validation record cited in the small-weight test.
    Serialization must preserve it along with the unchanged pressure result.
    """
    grid = np.array([[0.475, 0.025]] * 2)
    weights = np.array([1.0, 63.0])
    original = rstreng_2d_river_bottom(
        D, T, [X[0], X[-1]], grid, SMYS,
        projection=projection, circ_weights=weights,
    )
    permuted = rstreng_2d_river_bottom(
        D, T, [X[0], X[-1]], grid[:, ::-1], SMYS,
        projection=projection, circ_weights=weights[::-1],
    )
    payload = json.loads(json.dumps(asdict(permuted)))
    assert payload == json.loads(json.dumps(asdict(original)))
    weighted = projection == PROJECTION_AREA_WEIGHTED
    expected_depth = (0.475 + 63.0 * 0.025) / 64.0 if weighted else 0.475
    assert payload["d_eff_in"] == pytest.approx([expected_depth, expected_depth])
    assert payload["within_applicability"] is weighted
    assert payload["raw_grid_applicability"]["ok"] is False
    assert payload["details"]["raw_max_d_over_t"] == pytest.approx(0.95)
    assert payload["details"]["screening_eligible"] is False
    assert payload["details"]["sensitivity_only"] is weighted
    qualification = payload["details"]["applicability"]
    assert qualification["ok"] is False
    assert "RSTRENG_2D_RAW_DEPTH_OUTSIDE_APPLICABILITY" in qualification["flags"]
    assert ("RSTRENG_2D_SENSITIVITY_ONLY" in qualification["flags"]) is weighted


@pytest.mark.parametrize("projection", [PROJECTION_MAX, PROJECTION_AREA_WEIGHTED])
@pytest.mark.parametrize("raw_depth,raw_ok", [(0.399, True), (0.400, True), (0.401, False)])
def test_raw_depth_boundary_and_serialized_qualification(projection, raw_depth, raw_ok):
    """Hand calculation: .399/.5=.798, .400/.5=.8, .401/.5=.802.

    Synthetic boundary cases bracket the inclusive depth envelope from
    docs/domains/rstreng-2d-validation-2026-06-29.md, Purpose/Result surface
    (2026; ASME B31G-2012 basis). Equal-weight means halve each raw ratio.
    Sensitivity-only qualification follows the same record's Caveat.
    """
    from dataclasses import asdict
    import json

    r = rstreng_2d_river_bottom(
        D, T, [0.0, 8.0], [[raw_depth, 0.0]] * 2, SMYS, projection=projection,
    )
    weighted = projection == PROJECTION_AREA_WEIGHTED
    assert r.raw_grid_applicability.ok is raw_ok
    assert r.sensitivity_only is weighted
    assert r.screening_eligible is (raw_ok and not weighted)
    assert r.applicability.ok is r.screening_eligible
    assert ("RSTRENG_2D_SENSITIVITY_ONLY" in r.applicability.flags) is weighted
    # A plain dataclass/JSON consumer must retain both qualification dimensions.
    payload = json.loads(json.dumps(asdict(r)))
    assert payload["raw_grid_applicability"]["ok"] is raw_ok
    assert payload["details"]["sensitivity_only"] is weighted
    assert payload["details"]["screening_eligible"] is r.screening_eligible
    assert payload["details"]["applicability"] == r.applicability.to_dict()


def test_legacy_construction_without_raw_qualification_is_not_evaluated():
    """A legacy constructor supplies no raw measurements, so eligibility is unknown.

    The existing synthetic golden grid supplies the unchanged pressure result.
    No additional engineering limit is assumed for the missing source grid.
    """
    r = rstreng_2d_river_bottom(D, T, X, GRID, SMYS)
    legacy = RiverBottom2DResult(
        r.projection_rule, r.axial_positions_in, r.d_eff_in,
        r.governing_segment, r.result, r.within_applicability,
    )
    assert legacy.within_applicability is True
    assert legacy.raw_grid_applicability.ok is False
    assert legacy.screening_eligible is False
    assert "RSTRENG_2D_RAW_DEPTH_NOT_EVALUATED" in legacy.applicability.flags


def test_sensitivity_only_cannot_pass_even_with_raw_depth_in_range():
    """Synthetic rectangle. See docs/domains/rstreng-2d-validation-2026-06-29.md."""
    grid = [[0.400, 0.0]] * 2
    # z=100/12, M=sqrt(1+.6275*z-.003375*z²). For r=depth/t,
    # safe pressure = (62000/24)*(1-r)/(1-r/M)/1.39.
    maximum = rstreng_2d_river_bottom(D, T, [0, 10], grid, SMYS, maop_psi=1000)
    assert maximum.safe_pressure_psi == pytest.approx(552.09414)
    assert maximum.result.acceptable is False
    weighted = rstreng_2d_river_bottom(
        D, T, [0, 10], grid, SMYS, projection=PROJECTION_AREA_WEIGHTED, maop_psi=1000,
    )
    assert weighted.raw_grid_applicability.ok
    assert weighted.safe_pressure_psi == pytest.approx(1332.85710)
    assert not weighted.screening_eligible
    assert weighted.result.acceptable is None
    assert weighted.result.details["acceptance_gated_by"] == "sensitivity_only"


@pytest.mark.parametrize("field", ["D", "t", "smys_psi", "maop_psi", "safety_factor"])
@pytest.mark.parametrize("kind", ["complex_nan", "missing_time"])
def test_pressure_requires_real_scalars(field, kind):
    # A hidden NaN or NaT cannot supply a physical dimension, pressure or factor.
    args = dict(D=D, t=T, smys_psi=SMYS, maop_psi=500, safety_factor=1.39)
    args[field] = (np.complex128(complex(args[field], np.nan)) if kind == "complex_nan"
                   else np.timedelta64("NaT"))
    with pytest.raises(ValueError, match=field):
        rstreng_2d_river_bottom(axial_positions_in=[0, 10], depth_grid=[[0.1]] * 2, **args)


def test_projection_cannot_discard_nan_in_wall():
    with pytest.raises(ValueError, match="t "):
        project_grid([[0.1], [0.1]], np.complex128(complex(T, np.nan)))
