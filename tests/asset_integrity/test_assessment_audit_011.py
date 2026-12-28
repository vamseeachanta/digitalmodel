"""Synthetic hand checks for surface flaws, Paris growth and wall readings."""

from decimal import Decimal
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.asset_integrity.assessment import crack_fad as fad
from digitalmodel.asset_integrity.assessment.fe_crack_growth import (
    growth_life,
    interpolate,
)
from digitalmodel.asset_integrity.assessment.fe_crack_screen import assess_fe_crack
from digitalmodel.asset_integrity.assessment.ffs_coordinator import (
    FFSComponent,
    assess_component,
)

PLATE = dict(t_mm=10, sigma_m_mpa=100, sigma_y_mpa=350, sigma_u_mpa=500, k_mat=100)
LAW = dict(
    c=1e-10,
    m=2,
    threshold=2.4,
    e_ratio=1,
    threshold_rule="unchanged",
    basis="synthetic",
)


def test_reverse_bending_cannot_cancel_collapse():
    # Even the intact rectangular plastic moment implies 2*750/3 = 500 MPa
    # above the flow stress (350+500)/2 = 425 MPa.
    with pytest.raises(ValueError, match="sigma_b_mpa"):
        fad.assess_crack_like_flaw(
            a_mm=8, c_mm=8, sigma_b_mpa=-750, **dict(PLATE, sigma_m_mpa=0)
        )


def test_cutoff_adds_strengths_without_wrapping():
    # BS 7910 Option 1 flow/yield = 200/150. uint8 would wrap 400 to 144.
    strengths = np.uint8(150), np.uint8(250)
    assert fad.lr_max(*strengths) == pytest.approx(4 / 3)
    assert fad.fad_curve_option1(1, *strengths) == pytest.approx(0.558621, abs=1e-5)


@pytest.mark.parametrize("curve", [fad.fad_curve_option1, fad.fad_curve_api579_level2])
def test_curve_requires_ordered_strengths(curve):
    with pytest.raises(ValueError, match="sigma_u_mpa"):
        curve(0.5, 500, 400)


@pytest.mark.parametrize("curve", [fad.fad_curve_option1, fad.fad_curve_api579_level2])
@pytest.mark.parametrize("lr", [True, None, float("nan"), float("inf"), ""])
def test_invalid_load_ratio(curve, lr):
    with pytest.raises(ValueError, match="lr"):
        curve(lr, 500, 600)


@pytest.mark.parametrize("field", ["lr_max", "f_lr"])
@pytest.mark.parametrize("bad", [True, float("inf")])
def test_invalid_fad_limits_cannot_clear_a_point(field, bad):
    point = SimpleNamespace(lr=1, kr=0.8, lr_max=1.1, f_lr=0.9)
    assert fad.inside_fad(point)
    setattr(point, field, bad)
    with pytest.raises((TypeError, ValueError), match=field):
        fad.inside_fad(point)


@pytest.mark.parametrize("fn", [fad.newman_raju_k, fad.reference_stress_surface_flaw])
@pytest.mark.parametrize(
    "key,bad",
    [
        ("a_mm", True),
        ("c_mm", float("nan")),
        ("t_mm", float("inf")),
        ("sigma_m_mpa", True),
        ("sigma_b_mpa", None),
    ],
)
def test_invalid_plate_scalar(fn, key, bad):
    args = dict(a_mm=2, c_mm=10, t_mm=10, sigma_m_mpa=100)
    # alpha=0.1 gives 100/0.9 MPa. Newman-Raju deepest point uses
    # Q=1+1.464*0.2**1.65, F=M1+0.04*M2+0.0016*M3 at large width.
    expected = 100 / 0.9 if fn == fad.reference_stress_surface_flaw else 8.894702
    assert fn(**args) == pytest.approx(expected)
    args[key] = bad
    with pytest.raises(ValueError, match=key):
        fn(**args)


@pytest.mark.parametrize(
    "kwargs", [dict(width_mm=None), dict(phi_deg=-30), dict(phi_deg=270)]
)
def test_newman_raju_half_ellipse(kwargs):
    with pytest.raises(ValueError, match=next(iter(kwargs))):
        fad.newman_raju_k(2, 10, 10, 100, 50, **kwargs)


@pytest.mark.parametrize("energy,thickness", [(True, 25), (27, float("inf")), (0.5, 1)])
def test_charpy_requires_physical_toughness(energy, thickness):
    assert fad.kmat_from_charpy(27, 25) == pytest.approx(12 * 27**0.5)
    with pytest.raises(ValueError):
        fad.kmat_from_charpy(energy, thickness)


@pytest.mark.parametrize("tol", [0.01, 0.3])
def test_cap_is_an_inclusive_candidate(tol):
    # a <= c = length/2 = 0.500 mm. At the cap Kr=.02892 < .97988.
    assert fad.critical_flaw_depth_mm(length_mm=1, tol_mm=tol, **PLATE) == 0.5


def test_depth_fraction_must_be_numeric():
    with pytest.raises(ValueError, match="max_depth_fraction"):
        fad.critical_flaw_depth_mm(length_mm=2, max_depth_fraction=None, **PLATE)


MIXED = dict(
    length_mm=20, t_mm=12, sigma_m_mpa=-220, sigma_b_mpa=350,
    sigma_y_mpa=350, sigma_u_mpa=500, k_mat=100,
)
# Collapse limit, Annex P with flow stress (350+500)/2 = 425 MPa and
# a/t' = a/26.4 (c = 10 mm, t = 12 mm):
# a = 26.4 * (1 - sqrt(700/1275 + (220/425)**2)) = 2.537874 mm.
MIXED_LIMIT_MM = 26.4 * (1 - (700 / 1275 + (220 / 425) ** 2) ** 0.5)


def test_nonpositive_k_at_the_cap_still_brackets_a_valid_depth():
    # Both K are negative at the 10 mm cap; 2.5 mm is accepted at 423.986 MPa.
    assert MIXED_LIMIT_MM == pytest.approx(2.537874, abs=1e-6)
    coarse = fad.critical_flaw_depth_mm(tol_mm=0.1, **MIXED)
    assert MIXED_LIMIT_MM - 0.1 <= coarse <= MIXED_LIMIT_MM
    assert coarse == 2.5
    fine = fad.critical_flaw_depth_mm(tol_mm=1e-9, **MIXED)
    assert fine == pytest.approx(MIXED_LIMIT_MM, abs=1e-8)
    assert fine <= MIXED_LIMIT_MM + 1e-12


@pytest.mark.parametrize("tol", [0.1, 0.001])
def test_depth_recovers_after_a_rejected_midpoint(tol):
    plate = dict(
        t_mm=80, sigma_m_mpa=-265.1, sigma_b_mpa=400,
        sigma_y_mpa=830, sigma_u_mpa=920, k_mat=20,
    )
    # Newman-Raju surface opening vanishes at the positive root of
    # 0.11*a**2/60 + 0.34*a = 80*(1 - 265.1/400). The deep point is closed.
    rhs = 80 * (1 - 265.1 / 400)
    closure = 2 * rhs / (0.34 + (0.34**2 + 4 * 0.11 / 60 * rhs)**0.5)
    assert not fad.inside_fad(fad.assess_crack_like_flaw(a_mm=30, c_mm=60, **plate))
    assert fad.inside_fad(fad.assess_crack_like_flaw(a_mm=45, c_mm=60, **plate))
    depth = fad.critical_flaw_depth_mm(length_mm=120, tol_mm=tol, **plate)
    assert closure - tol <= depth < closure
    assert fad.inside_fad(fad.assess_crack_like_flaw(a_mm=depth, c_mm=60, **plate))


def test_depth_recovers_in_an_interior_interval_with_positive_k_at_cap():
    # Newman-Raju Kr vs Option 1 height at 53, 54 and 55 mm:
    # .705115 > .691566, .657626 < .680422, .608293 > .588118.
    # The final crossing is at Lr=711.624379/710, Kr=.612400.
    plate = dict(
        t_mm=80, sigma_m_mpa=-250, sigma_b_mpa=400,
        sigma_y_mpa=710, sigma_u_mpa=740, k_mat=18,
    )
    depth = fad.critical_flaw_depth_mm(length_mm=120, tol_mm=0.001, **plate)
    assert 54.91814634 - 0.001 <= depth <= 54.91814635
    assert fad.inside_fad(fad.assess_crack_like_flaw(a_mm=depth, c_mm=60, **plate))


def test_pure_compression_is_still_unsupported():
    with pytest.raises(ValueError, match="stress intensity is not positive"):
        fad.critical_flaw_depth_mm(tol_mm=0.1, **dict(MIXED, sigma_m_mpa=-100, sigma_b_mpa=0))


def test_numpy_integer_dimensions_match_python_numbers():
    numpy_inputs = dict(MIXED, length_mm=np.int32(20), t_mm=np.int32(12))
    assert fad.critical_flaw_depth_mm(tol_mm=0.1, **numpy_inputs) == 2.5


def test_depth_search_uses_the_converted_real_scalars():
    inputs = {key: Decimal(value) for key, value in MIXED.items()}
    assert fad.critical_flaw_depth_mm(tol_mm=Decimal("0.1"), **inputs) == 2.5


@pytest.mark.parametrize(
    "key,bad",
    [
        ("tol_mm", np.timedelta64(1, "s")),
        ("t_mm", np.ma.masked),
        ("length_mm", None),
        ("tol_mm", 1j),
        ("t_mm", "12"),
        ("max_depth_fraction", np.bool_(True)),
        ("max_depth_fraction", float("nan")),
        ("cvn_joules", np.ma.masked),
        ("cvn_joules", np.timedelta64(1, "D")),
        ("cvn_joules", np.datetime64("2026-01-01")),
        ("cvn_joules", np.bool_(True)),
        ("cvn_joules", float("nan")),
        ("cvn_joules", "bad"),
        ("cvn_joules", 1j),
    ],
)
def test_depth_search_refuses_non_numeric_inputs(key, bad):
    with pytest.raises(ValueError, match=key):
        fad.critical_flaw_depth_mm(**{**MIXED, "tol_mm": 0.1, key: bad})


def test_bisection_stops_at_float_resolution(monkeypatch):
    original = fad.inside_fad
    calls = 0

    def bounded(point):
        nonlocal calls
        calls += 1
        assert calls < 100, "bisection stalled between adjacent floats"
        return original(point)

    monkeypatch.setattr(fad, "inside_fad", bounded)
    inputs = dict(
        length_mm=80,
        t_mm=20,
        sigma_m_mpa=300,
        sigma_b_mpa=60,
        sigma_y_mpa=550,
        sigma_u_mpa=620,
        k_mat=60,
    )
    depth = fad.critical_flaw_depth_mm(tol_mm=1e-17, **inputs)
    assert depth == pytest.approx(
        fad.critical_flaw_depth_mm(tol_mm=1e-10, **inputs), abs=1e-10
    )


@pytest.mark.parametrize(
    "table,x", [([], 1), ([(0, 1), (1, 0.5)], True), ([(0, 1), (1, float("nan"))], 0.5)]
)
def test_interpolation_needs_real_pairs_and_query(table, x):
    assert interpolate([(0, 1), (1, 0.5)], 0.5) == 0.75
    with pytest.raises(ValueError):
        interpolate(table, x)


def test_history_cannot_grow_past_a_threshold_knot():
    # For m=2 and linear K, N=da/(C*K0*K1)=416666.67 to the knot.
    # Starting at K=2.4 gives arrest, so there is no second arrival.
    states = [
        dict(
            a_m=a,
            delta_k=k,
            k_primary=10,
            k_secondary=0,
            k_residual=0,
            reference_mpa=100,
        )
        for a, k in [(0.001, 10), (0.002, 2.4), (0.003, 10)]
    ]
    result = assess_fe_crack(
        dict(
            basis="synthetic",
            envelope_basis="synthetic",
            secondary_basis="synthetic",
            k_mat_mpa_sqrt_m=100,
            yield_mpa=200,
            lr_max=1,
            secondary_factor=1,
            envelope=[[0, 1], [1, 0.5]],
            states=states,
            growth=LAW,
            history=[[0.001, 0], [0.002, 416667], [0.003, 833334]],
            history_basis="synthetic",
            history_tolerance_fraction=0.01,
        )
    )
    assert result["growth"]["cycles_to_arrest"] == pytest.approx(
        0.001 / (1e-10 * 10 * 2.4)
    )
    history = result["checks"]["history"]
    assert history["status"] == "FLAG"
    assert history["cycle_ratios"] == [pytest.approx(1.0000008), None]


@pytest.mark.parametrize("ratio,multiplier", [(0.8, 1), (1, 0.8)])
def test_scaled_threshold_equality_arrests(ratio, multiplier):
    # 3 * 0.8 = 2.4 MPa sqrt(m) at the initial depth.
    result = growth_life(
        [(0.001, 3), (0.002, 3)], dict(LAW, e_ratio=ratio), multiplier=multiplier
    )
    assert result["status"] == "ARRESTED"
    assert result["cycles_to_arrest"] == 0
    assert result["cycles"] is None


PIPE = FFSComponent("synthetic", "B31.8", 12.75, 0.5, 1000, 52000, 0.005)


def test_forced_assessment_type_requires_text():
    grid = np.full((6, 6), 0.48)
    assert assess_component(PIPE, grid).t_min_in == pytest.approx(
        12750 / (2 * 52000 * 0.72)
    )
    with pytest.raises(ValueError, match="force_type"):
        assess_component(PIPE, grid, force_type=False)
