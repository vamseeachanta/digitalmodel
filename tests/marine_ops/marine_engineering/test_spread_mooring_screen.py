"""Spread-mooring screen, intact and one line lost (PRO-134, #5463). Invented inputs."""

import math

import numpy as np
import pytest
from scipy.optimize import brentq

from digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen import screen

DEPTH, LENGTH, W, R, PRE = 200.0, 1000.0, 1500.0, 30.0, 1.0e6
FAIRLEAD_Z = -10.0
RISE = DEPTH + FAIRLEAD_Z


def _symmetric(load=4.0e5, heading=0.0, ea=1e15):
    lines = []
    for i, az in enumerate((0.0, 90.0, 180.0, 270.0)):
        lines.append({
            "name": f"L{i + 1}",
            "fairlead": [R * math.cos(math.radians(az)), R * math.sin(math.radians(az)), FAIRLEAD_Z],
            "segments": [{"name": "chain", "length": LENGTH, "weight_per_length": W, "ea": ea, "mbl": 8.0e6}],
            "pretension": PRE,
        })
    return {"water_depth": DEPTH, "lines": lines, "load": {"magnitude": load, "heading_deg": heading}}


def _h_of_span(x):
    """Closed-form inextensible grounded catenary (Irvine 1981): H for a given span."""
    def span_of(h):
        a = h / W
        s = math.sqrt(RISE**2 + 2 * RISE * a)
        return LENGTH - s + a * math.asinh(s / a)
    h_liftoff = W * (LENGTH**2 - RISE**2) / (2 * RISE)  # suspended length = L
    return brentq(lambda h: span_of(h) - x, 1e-6, h_liftoff, xtol=1e-9)


def test_symmetric_four_line_case_matches_a_hand_calculation():
    # Hand: pretension fixes H0 = T - w z and the span X0; under a load F along +x
    # the offset d solves F = H(X0 + d) - H(X0 - d) + 2 H(s) d / s, s = sqrt(X0^2 + d^2),
    # the last term from the two side lines.
    h0 = PRE - W * RISE
    x0 = brentq(lambda x: _h_of_span(x) - h0, LENGTH - RISE + 0.1, 960.0)  # 960 m: H = 1.34 MN > H0, below lift-off
    force = 4.0e5

    def balance(d):
        s = math.hypot(x0, d)
        return _h_of_span(x0 + d) - _h_of_span(x0 - d) + 2 * _h_of_span(s) * d / s - force

    d_hand = brentq(balance, 1e-6, 10.0, xtol=1e-10)
    out = screen(_symmetric(load=force))
    intact = out["intact"]
    assert intact["offset_x_m"] == pytest.approx(d_hand, rel=1e-5)
    assert abs(intact["offset_y_m"]) < 1e-6
    tensions = {row["line"]: row["fairlead_tension_N"] for row in intact["lines"]}
    assert tensions["L2"] == pytest.approx(tensions["L4"], rel=1e-9)
    assert tensions["L3"] == pytest.approx(_h_of_span(x0 + d_hand) + W * RISE, rel=1e-5)
    k = np.array(intact["stiffness_N_per_m"])
    assert k[0, 1] == pytest.approx(0.0, abs=1e-6 * k[0, 0])


def test_zero_load_reproduces_the_pretension():
    out = screen(_symmetric(load=0.0, ea=7.0e8))
    for row in out["intact"]["lines"]:
        assert row["fairlead_tension_N"] == pytest.approx(PRE, rel=1e-8)
    assert out["intact"]["offset_m"] == pytest.approx(0.0, abs=1e-6)


@pytest.mark.parametrize("heading, worst", [(0.0, "L3"), (90.0, "L4"), (200.0, "L1")])
def test_worst_line_is_found_from_every_case(heading, worst):
    out = screen(_symmetric(load=4.0e5, heading=heading, ea=7.0e8))
    assert [c["removed_line"] for c in out["line_removed"]] == ["L1", "L2", "L3", "L4"]
    assert out["worst_line_to_lose"] == worst
    worst_case = min(out["line_removed"], key=lambda c: c["min_safety_factor"])
    assert out["worst_case_min_safety_factor"] == worst_case["min_safety_factor"]
    assert out["worst_case_min_safety_factor"] < out["intact"]["min_safety_factor"]
    assert "not included" in out["method"]["transient_overshoot"]


def test_missing_input_is_refused_by_name():
    inputs = _symmetric()
    del inputs["lines"][2]["pretension"]
    with pytest.raises(ValueError, match=r"lines\[2\]: missing input pretension"):
        screen(inputs)
    inputs = _symmetric()
    del inputs["load"]["heading_deg"]
    with pytest.raises(ValueError, match="missing input heading_deg"):
        screen(inputs)
    inputs = _symmetric()
    del inputs["water_depth"]
    with pytest.raises(ValueError, match="missing input water_depth"):
        screen(inputs)


@pytest.mark.parametrize(
    "where, edit",
    [
        ("inputs", lambda d: d.update(current=1.0)),
        (r"lines\[1\]", lambda d: d["lines"][1].update(azimuth=45.0)),
        (r"lines\[0\]\.segments\[0\]", lambda d: d["lines"][0]["segments"][0].update(diameter=0.1)),
        ("load", lambda d: d["load"].update(heading=90.0)),
        (r"hull_points\[0\]", lambda d: d.update(hull_points=[{"name": "p", "point": [0, 0, -5], "radius": 1}])),
    ],
)
def test_unknown_key_is_refused_by_name(where, edit):
    """#5484: a key the screen does not read (a misspelled azimuth_deg) is refused, not ignored."""
    inputs = _symmetric()
    edit(inputs)
    with pytest.raises(ValueError, match=rf"{where}: unknown key"):
        screen(inputs)


def test_clearance_is_signed_and_negative_means_contact():
    inputs = _symmetric(load=0.0, ea=7.0e8)
    # 20 m out along line 1 the line is just below the fairlead; one point well above
    # it is clear, one well below it is in contact.
    inputs["hull_points"] = [
        {"name": "above", "point": [R + 20.0, 0.0, FAIRLEAD_Z]},
        {"name": "below", "point": [R + 20.0, 0.0, -150.0]},
        {"name": "behind", "point": [-5.0, 0.0, -15.0]},
    ]
    clearance = next(r for r in screen(inputs)["intact"]["lines"] if r["line"] == "L1")["clearance"]
    assert clearance["above"]["signed_clearance_m"] > 0
    assert clearance["below"]["signed_clearance_m"] < 0
    assert clearance["above"]["out_of_plane_offset_m"] == pytest.approx(0.0, abs=1e-9)
    assert clearance["behind"]["status"] == "not_evaluated"


def test_low_pretension_large_load_reaches_equilibrium():
    # Codex review on #5474: the linear first guess was about 2,329 m; the
    # equilibrium is about 145 m. The damped solve must reach it.
    inputs = _symmetric(load=4.0e6, ea=7.0e8)
    for line in inputs["lines"]:
        line["pretension"] = 3.0e5
    out = screen(inputs)
    intact = out["intact"]
    assert 100.0 < intact["offset_x_m"] < 200.0
    assert abs(intact["offset_y_m"]) < 1e-6
    lee = next(row for row in intact["lines"] if row["line"] == "L3")
    assert lee["horizontal_tension_N"] > 0.5 * 4.0e6  # the lee line carries most of the load
