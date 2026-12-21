"""Invented spreads. Integrate local strain and solve all line forces and offset together."""

import math

import numpy as np
import pytest
from scipy.optimize import root

from digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen import screen

# Each row is length (m), wet weight (kN/m), EA (kN), breaking load (kN).
CHAIN = [(300, 1, 100_000, 1000)]
MIXED = [(100, 1, 100_000, 1000), (150, 0.2, 20_000, 550), (50, 1, 100_000, 1000)]
NODES, WEIGHTS = np.polynomial.legendre.leggauss(48)
AXES = np.array([[1, 0], [0, 1], [-1, 0], [0, -1]])


def integrate(parts, h, v):
    """Integrate (1/T + 1/EA) (H,V) over unstretched length by Gauss quadrature."""
    x = z = bed = 0.0
    tensions = []
    for length, w, ea, strength in reversed(parts):
        free = min(length, v / w)
        floor = length - free
        bed += floor
        x += floor * (1 + h / ea)
        if free > 0:
            vertical = v - w * free * (1 + NODES) / 2
            scale = free / 2 * WEIGHTS * (1 / np.hypot(h, vertical) + 1 / ea)
            x += h * sum(scale)
            z += vertical @ scale
        top = math.hypot(h, v)
        v = max(0, v - w * length)
        tensions.append((top, math.hypot(h, v), strength / top if top else math.inf))
    return x, z, bed, v, tensions[::-1]


def balance(parts, h, v, axes, load):
    x, z, *_ = integrate(parts, h, v)

    def residual(q):
        vectors = x * axes - q[:2]
        spans = np.linalg.norm(vectors, axis=1)
        forces = q[2:].reshape(-1, 2)
        # A negative first unknown measures surplus bed length at zero H.
        equations = load + (np.maximum(0, forces[:, 0]) / spans) @ vectors
        ends = []
        for a, b in forces:
            dx, dz, *_ = integrate(parts, max(a, 0), b)
            ends.append((dx + min(a, 0), dz))
        return np.r_[equations, (ends - np.column_stack([spans, np.full_like(spans, z)])).ravel()]

    q = root(residual, [0, 0] + [h, v] * len(axes), tol=1e-11).x
    assert np.max(abs(residual(q))) < 1e-7 and min(q[3::2]) > 0
    q[2::2] = np.maximum(0, q[2::2])
    return q[:2], q[2:].reshape(-1, 2)


def spread(parts, h, v, load, angle):
    segments = [
        dict(name=str(i), length=length, weight_per_length=w * 1000, ea=ea * 1000, mbl=mbl * 1000)
        for i, (length, w, ea, mbl) in enumerate(parts)
    ]
    return dict(
        water_depth=10 + integrate(parts, h, v)[1],
        lines=[
            dict(
                name=str(i),
                fairlead=[0, 0, -10],
                azimuth_deg=i * 90,
                pretension=1000 * math.hypot(h, v),
                segments=segments,
            )
            for i in range(4)
        ],
        load=dict(magnitude=load * 1000, heading_deg=angle),
    )


@pytest.mark.parametrize("parts,h,v", [(CHAIN, 90, 150), (CHAIN, 200, 300), (MIXED, 180, 220)])
@pytest.mark.parametrize(
    "load,angle",
    [
        (0, 0),
        (1, 90),
        (10, 180),
        (20, 270),
        (25, -20),
        (40, 45),
        (50, 405),
        (60, 110),
        (90, 225),
        (150, 32),
    ],
)
def test_spread(parts, h, v, load, angle):
    out = screen(spread(parts, h, v, load, angle))
    a = math.radians(angle)
    force = load * np.array([math.cos(a), math.sin(a)])
    x = integrate(parts, h, v)[0]
    for i in range(4):
        assert out["anchors"][str(i)] == pytest.approx(x * AXES[i], abs=2e-6)
    assert {case["removed_line"] for case in out["line_removed"]} == set("0123")
    assert len(out["line_removed"]) == 4
    if not load and v == 150:
        # A longitudinal pair sees dH/dX at fixed rise. The side pair rotates by dq/X.
        def span(a):
            b = root(lambda b: integrate(parts, a, b[0])[1] - integrate(parts, h, v)[1], v).x[0]
            return integrate(parts, a, b)[0]

        stiffness = 2000 * (0.002 / (span(h + 0.001) - span(h - 0.001)) + h / x)
        assert out["intact_stiffness_along_load_N_per_m"] == pytest.approx(stiffness, rel=1e-5)
    factors, offsets = [], []
    for case in [out["intact"], *out["line_removed"]]:
        ids = [i for i in range(4) if str(i) != case["removed_line"]]
        q, forces = balance(parts, h, v, AXES[ids], force)
        assert [case["offset_x_m"], case["offset_y_m"]] == pytest.approx(q, abs=2e-5)
        assert [r["line"] for r in case["lines"]] == list(map(str, ids))
        margins = []
        for row, (horizontal, vertical) in zip(case["lines"], forces):
            _, _, bed, anchor_v, tensions = integrate(parts, horizontal, vertical)
            assert row["slack"] == (horizontal == 0)
            assert row["horizontal_tension_N"] == pytest.approx(horizontal * 1000, abs=0.1)
            assert row["anchor_vertical_force_N"] == pytest.approx(anchor_v * 1000, abs=0.1)
            assert row["grounded_length_m"] == pytest.approx(bed, abs=2e-5)
            assert row["fairlead_tension_N"] == pytest.approx(
                1000 * math.hypot(horizontal, vertical), abs=0.1
            )
            for segment, (top, bottom, sf) in zip(row["segments"], tensions, strict=True):
                margins.append(sf)
                assert segment["tension_top_N"] == pytest.approx(top * 1000, abs=0.1)
                assert segment["tension_bottom_N"] == pytest.approx(bottom * 1000, abs=0.1)
                assert segment["safety_factor"] == pytest.approx(sf, rel=2e-6)
        assert case["min_safety_factor"] == pytest.approx(min(margins), rel=2e-6)
        if case["removed_line"] is not None:
            factors.append(min(margins))
            offsets.append(math.hypot(*q))
    assert out["worst_case_min_safety_factor"] == pytest.approx(min(factors), rel=2e-6)
    assert out["largest_offset_m"] == pytest.approx(max(offsets), abs=2e-5)


@pytest.mark.parametrize("bad", [[0, 0, float("nan")], [0, float("inf"), -10], [True, 1, -9]])
def test_invalid_clearance_coordinate(bad):
    data = spread(CHAIN, 90, 150, 0, 0)
    data["hull_points"] = [dict(name="edge", point=bad)]
    with pytest.raises(ValueError, match="point"):
        screen(data)


def test_clearance_point_cannot_overwrite_contact():
    data = spread(CHAIN, 90, 150, 0, 0)
    data["hull_points"] = [dict(name="edge", point=[0, 0, z]) for z in (-11, -9)]
    with pytest.raises(ValueError, match="unique"):
        screen(data)


def test_bad_hull_points_cannot_be_treated_as_no_clearance_request():
    data = spread(CHAIN, 90, 150, 0, 0)
    data["hull_points"] = {}
    with pytest.raises(ValueError, match="hull_points"):
        screen(data)
