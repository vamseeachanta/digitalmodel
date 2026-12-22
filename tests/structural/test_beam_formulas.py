"""Consistency checks of the AISC beam-diagram cases (textbook identities)."""
import math

import pytest

from digitalmodel.structural import beam_formulas as BF

EI = 2.0e4


def test_rectangle_second_moment():
    assert BF.rectangle_second_moment(6.0, 4.0) == pytest.approx(32.0)


def test_simple_uniform():
    r = BF.simple_uniform(2.0, 10.0, 5.0, EI)
    assert r["R"] == 10.0 and r["Mmax"] == pytest.approx(25.0) and r["Mx"] == pytest.approx(25.0)
    assert r["Vx"] == 0.0
    assert r["dx"] == pytest.approx(r["dmax"])  # mid-span
    assert r["dmax"] == pytest.approx(5 * 2 * 1e4 / (384 * EI))


def test_point_loads_on_simple_beam():
    c = BF.simple_center_load(8.0, 10.0, 5.0, EI)
    p = BF.simple_point_load(8.0, 5.0, 5.0, 5.0, EI)
    assert (p["R1"], p["Mmax"], p["dmax"], p["da"], p["dx"]) == pytest.approx((c["R"], c["Mmax"], c["dmax"], c["dmax"], c["dx"]))
    q = BF.simple_point_load(8.0, 6.0, 4.0, 6.0, EI)
    assert q["dx"] == pytest.approx(q["dx_beyond"]) == pytest.approx(q["da"])
    s = BF.simple_two_symmetric_loads(3.0, 2.0, 10.0, 2.0, EI)
    assert s["dx"] == pytest.approx(s["dx_mid"])  # continuous at x = a
    assert BF.simple_two_symmetric_loads(3.0, 2.0, 10.0, 5.0, EI)["dx_mid"] == pytest.approx(s["dmax"])


def test_cantilevers():
    u = BF.cantilever_uniform(2.0, 4.0, 0.0, EI)
    assert u["dx"] == pytest.approx(u["dmax"]) and u["Mmax"] == 16.0
    e = BF.cantilever_end_load(5.0, 4.0, 0.0, EI)
    assert e["dx"] == pytest.approx(e["dmax"]) and BF.cantilever_end_load(5.0, 4.0, 4.0, EI)["dx"] == pytest.approx(0.0)
    p = BF.cantilever_point_load(5.0, 0.0, 4.0, 0.0, EI)
    assert p["dmax"] == pytest.approx(e["dmax"]) and p["da"] == pytest.approx(e["dmax"])
    q = BF.cantilever_point_load(5.0, 1.0, 3.0, 1.0, EI)
    assert q["dx"] == pytest.approx(q["da"]) == pytest.approx(q["dx_beyond"])


def test_propped_and_fixed():
    p = BF.propped_uniform(1.0, 8.0, 3.0, EI)  # x = 3 l / 8
    assert p["Mx"] == pytest.approx(p["M1"]) and p["Vx"] == pytest.approx(0.0)
    assert p["R1"] + p["R2"] == pytest.approx(8.0)
    c = BF.propped_center_load(16.0, 8.0, 4.0, EI)
    assert c["Mx"] == pytest.approx(c["M1"]) and c["Mx_beyond"] == pytest.approx(c["M1"])
    assert c["dx"] == pytest.approx(c["d_load"]) == pytest.approx(c["dx_beyond"])
    f = BF.fixed_uniform(12.0, 2.0, 1.0, EI)
    assert f["Mx"] == pytest.approx(f["M1"]) and f["dx"] == pytest.approx(f["dmax"])
    fc = BF.fixed_center_load(8.0, 10.0, 5.0, EI)
    fp = BF.fixed_point_load(8.0, 5.0, 5.0, 5.0, EI)
    assert (fp["R1"], fp["M1"], fp["Ma"], fp["dmax"], fp["dx"]) == pytest.approx((fc["R"], fc["Mmax"], fc["Mmax"], fc["dmax"], fc["dmax"]))
    assert BF.fixed_point_load(8.0, 6.0, 4.0, 6.0, EI)["dx"] == pytest.approx(BF.fixed_point_load(8.0, 6.0, 4.0, 6.0, EI)["da"])


def test_two_span_equilibrium():
    t = BF.two_span_uniform(2.0, 5.0, EI)
    assert 2 * t["R1"] + t["R2"] == pytest.approx(2 * 2.0 * 5.0)
    assert t["M1"] == pytest.approx(6.25) and t["M2"] == pytest.approx(9 * 50 / 128)
    with pytest.raises(ValueError):
        BF.simple_uniform(1.0, 10.0, 11.0, EI)
