"""Golden cases for alternative burst limits and ovality collapse (#7828).

The golden values are the issue's synthetic cases, computed from a
re-implementation of the legacy workbook macros (absolute tolerance 1e-3 psi).
"""
from __future__ import annotations

import pytest

from digitalmodel.well.tubulars.api_5c3_collapse import axial_stress_equivalent_yield
from digitalmodel.well.tubulars.burst_collapse_limits import (
    axial_wall_stress,
    burst_limits,
    tamano_collapse,
    timoshenko_collapse,
)

ABS = 1e-3

BURST_CASES = [
    # (D, t, sy, su, Fa), expected rows
    (
        (9.625, 0.545, 80000.0, 100000.0, 0.0),
        {
            "api": 7927.2727, "barlow_od": 9059.7403, "thin_wall_id": 10216.7545,
            "thin_wall_rupture": 12770.9432, "tresca_first_yield": 8546.7472,
            "lame_hoop_first_yield": 9569.0504, "von_mises_capped_end": 9868.9336,
            "von_mises_open_end": 8986.2304, "tresca_full_plastic": 9615.0819,
            "hill_full_plastic": 11102.5403, "plastic_failure_axial": 9887.5866,
        },
    ),
    (
        (7.0, 0.5, 110000.0, 125000.0, 300000.0),
        {
            "api": 13750.0, "barlow_od": 15714.2857, "thin_wall_id": 18333.3333,
            "thin_wall_rupture": 20833.3333, "tresca_first_yield": 14591.8367,
            "lame_hoop_first_yield": 16823.5294, "von_mises_capped_end": 16849.2017,
            "von_mises_open_end": 15511.4402, "tresca_full_plastic": 16956.5748,
            "hill_full_plastic": 19579.766, "plastic_failure_axial": 19124.6832,
        },
    ),
    (
        (13.375, 0.48, 55000.0, 75000.0, 100000.0),
        {
            "api": 3454.2056, "barlow_od": 3947.6636, "thin_wall_id": 4252.9199,
            "thin_wall_rupture": 5799.4362, "tresca_first_yield": 3805.9904,
            "lame_hoop_first_yield": 4088.9446, "von_mises_capped_end": 4394.7792,
            "von_mises_open_end": 3934.8228, "tresca_full_plastic": 4096.5031,
            "hill_full_plastic": 4730.2343, "plastic_failure_axial": 4339.9817,
        },
    ),
]


@pytest.mark.parametrize("inputs,expected", BURST_CASES)
def test_burst_rows_match_golden(inputs, expected):
    d, t, sy, su, fa = inputs
    rows = burst_limits(d, t, sy, uts_psi=su, axial_lbf=fa)
    assert set(rows) == set(expected)
    for name, value in expected.items():
        assert rows[name]["pressure_psi"] == pytest.approx(value, abs=ABS), name
        assert rows[name]["basis"]


def test_rupture_falls_back_to_yield_without_uts():
    rows = burst_limits(7.0, 0.5, 110000.0)
    assert rows["thin_wall_rupture"]["pressure_psi"] == pytest.approx(
        rows["thin_wall_id"]["pressure_psi"]
    )


@pytest.mark.parametrize("d,t,sy", [(9.625, 0.545, 80000.0), (7.0, 0.5, 110000.0)])
def test_plastic_failure_zero_axial_between_first_yield_and_hill(d, t, sy):
    rows = burst_limits(d, t, sy, axial_lbf=0.0)
    p = rows["plastic_failure_axial"]["pressure_psi"]
    assert rows["von_mises_capped_end"]["pressure_psi"] < p
    assert p < rows["hill_full_plastic"]["pressure_psi"]


COLLAPSE_CASES = [
    # (D, t, sy, Fa, ovality %, eccentricity %, residual psi), (D/t, sa, sya, timo, tamano)
    ((10.0, 0.5, 80000.0, 200000.0, 0.0, 0.0, 0.0),
     (20.0, 13402.5215, 72452.2566, 7245.2257, 7415.4885)),
    ((9.625, 0.435, 110000.0, 0.0, 0.5, 10.0, -15000.0),
     (22.126437, 0.0, 110000.0, 5045.8474, 5615.1775)),
    ((13.375, 0.5, 55000.0, 100000.0, 1.0, 5.0, 0.0),
     (26.75, 4944.6196, 52360.7373, 2000.3917, 2710.886)),
]


@pytest.mark.parametrize("inputs,expected", COLLAPSE_CASES)
def test_collapse_matches_golden(inputs, expected):
    d, t, sy, fa, ov, ecc, sr = inputs
    dt_exp, sa_exp, sya_exp, timo_exp, tam_exp = expected
    sa = axial_wall_stress(d, t, fa)
    sya = axial_stress_equivalent_yield(sy, sa)
    assert d / t == pytest.approx(dt_exp, abs=1e-6)
    assert sa == pytest.approx(sa_exp, abs=ABS)
    assert sya == pytest.approx(sya_exp, abs=ABS)
    assert timoshenko_collapse(d / t, sya, ov) == pytest.approx(timo_exp, abs=ABS)
    assert tamano_collapse(d / t, sya, ov, ecc, sr) == pytest.approx(tam_exp, abs=ABS)


@pytest.mark.parametrize(
    "kwargs",
    [
        dict(od=7.0, wt=3.5, yield_psi=80000.0),  # D = 2t
        dict(od=7.0, wt=0.0, yield_psi=80000.0),
        dict(od=7.0, wt=0.5, yield_psi=float("nan")),
        dict(od=7.0, wt=0.5, yield_psi=80000.0, uts_psi=70000.0),  # su < sy
    ],
)
def test_burst_rejects_invalid_inputs(kwargs):
    with pytest.raises(ValueError):
        burst_limits(**kwargs)


def test_collapse_rejects_invalid_inputs():
    with pytest.raises(ValueError):
        timoshenko_collapse(1.0, 80000.0, 0.5)
    with pytest.raises(ValueError):
        tamano_collapse(20.0, float("inf"), 0.5, 5.0, 0.0)


def test_negative_imperfections_rejected():
    with pytest.raises(ValueError, match="ovality_pct"):
        timoshenko_collapse(14, 110000, -0.1)
    with pytest.raises(ValueError, match="ovality_pct"):
        tamano_collapse(14, 110000, -0.1, 5, 0)
    with pytest.raises(ValueError, match="eccentricity_pct"):
        tamano_collapse(20, 80000, 0.5, -10, 0)


@pytest.mark.parametrize("nu", [float("nan"), float("inf"), -1, 0.5, 0.6, 1])
@pytest.mark.parametrize("solver,args", [
    (timoshenko_collapse, (20, 80000, 0.5)),
    (tamano_collapse, (20, 80000, 0.5, 5, 0)),
])
def test_isotropic_poisson_range(solver, args, nu):
    with pytest.raises(ValueError, match="nu"):
        solver(*args, nu=nu)


def test_round_ring_at_elastic_yield_intersection():
    # D/t = sqrt(E / ((1 - nu**2) Y)), so both roots equal 2Y / (D/t).
    assert timoshenko_collapse(22.52077091419692, 65000, 0) == pytest.approx(5772.448931, abs=ABS)


@pytest.mark.parametrize("force", [860000, -860000])
def test_axial_overload_has_no_single_burst_limit(force):
    # Wall area pi * (3.5**2 - 3**2) in^2 gives 816814.09 lbf at yield.
    with pytest.raises(ValueError, match="axial"):
        burst_limits(7, 0.5, 80000, axial_lbf=force)


def test_tamano_rejects_negative_capacity():
    reduced = axial_stress_equivalent_yield(80000, axial_wall_stress(7, 0.5, 810000))
    assert reduced == pytest.approx(1318.466527)
    with pytest.raises(ValueError, match="Tamano"):
        tamano_collapse(14, reduced, 0.5, 5, -15000)


def test_tamano_requires_real_root_and_allows_signed_residual():
    with pytest.raises(ValueError, match="Tamano"):
        tamano_collapse(20, 80000, 0.1, 2, 10000)
    assert tamano_collapse(20, 80000, 0.5, 5, 10000) > 0
    assert tamano_collapse(20, 80000, 1 / 0.0808, 0, 0) == 0


def test_collapse_sources_distinguish_editions():
    from digitalmodel.well.tubulars import burst_collapse_limits

    references = " ".join(burst_collapse_limits.__doc__.split())
    assert "API Bulletin 5C3, 6th edition (1994), Formula 8" in references
    assert "Nippon Steel Technical Report No. 26" in references
    assert "DEA-130" in references
