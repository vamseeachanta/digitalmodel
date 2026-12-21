"""Synthetic tensioner envelopes from triangle height and mean end strain."""

from decimal import Decimal, localcontext

import pytest

from digitalmodel.drilling_riser.heave_response import RiserTravelInput, riser_travel


@pytest.mark.parametrize("length", [1000, 2000, 10000])
@pytest.mark.parametrize("basis", ["tensioned", "untensioned"])
@pytest.mark.parametrize(
    "steady,dynamic,heave,tide,draft,w",
    [
        (0, 0, 0, 0, 0, 0),
        (30, 10, 2, 1, 0.5, 500),
        (0, 600, 0, 0, 0, 200),
        (700, 99, 5, 0.25, 1, 599),
        (999, 0.999999, 0.5, 0.25, 3, 50),
    ],
)
def test_stroke(length, basis, steady, dynamic, heave, tide, draft, w):
    # Keep 1 N residual bottom tension in the highest-weight case.
    top = 599 * length + 1
    ea = 1_000_000_000
    data = RiserTravelInput(length, top, w, ea, steady, dynamic, heave, tide, draft, 4, 200, basis)
    bottom = top - w * length
    extension = (bottom + top) * length / (2 * ea)

    def drop(x):
        with localcontext() as ctx:
            ctx.prec = 50
            return float(length - (Decimal(length) ** 2 - Decimal(x) ** 2).sqrt())

    up = heave + tide + draft + (extension if basis == "untensioned" else 0)
    down = heave + tide + draft + drop(steady + dynamic)
    r = riser_travel(data)
    assert r.bottom_tension_n == bottom
    assert r.stretch_m == pytest.approx(extension, rel=1e-12)
    assert r.set_down_steady_m == pytest.approx(drop(steady), abs=1e-10)
    assert r.set_down_total_m == pytest.approx(drop(steady + dynamic), abs=1e-10)
    assert [r.up_travel_m, r.down_travel_m] == pytest.approx([up, down], abs=1e-10)
    assert [r.up_margin_m, r.down_margin_m] == pytest.approx([4 - up, 200 - down], abs=1e-10)
    assert r.verdict.startswith("PASS" if up <= 4 and down <= 200 else "FAIL")


def test_large_triangle_cannot_pass_with_nan_margin():
    r = riser_travel(RiserTravelInput(5e160, 1, 0, 1e4, 3e160, 0, 0, 0, 0, 0, 0, "tensioned"))
    assert r.down_margin_m == pytest.approx(-1e160)
    assert r.verdict.startswith("FAIL")


def test_overflow_cannot_hide_stretch():
    with pytest.raises(ValueError, match="stretch"):
        riser_travel(RiserTravelInput(1000, 1e307, 5e303, 1, 0, 0, 0, 0, 0, 10, 10, "untensioned"))


def test_small_stop_overrun_is_visible():
    r = riser_travel(RiserTravelInput(1000, 1, 0, 1e6, 0, 0, 1.0001, 0, 0, 1, 2, "tensioned"))
    assert r.up_margin_m == pytest.approx(-0.0001)
    assert r.verdict.startswith("FAIL") and "0.0001 m" in r.verdict


def test_overflow_of_amplitudes_is_refused():
    with pytest.raises(ValueError, match="up_travel_m"):
        riser_travel(RiserTravelInput(1000, 1, 0, 1e4, 0, 0, 1e308, 1e308, 0, 10, 10, "tensioned"))
