"""#4277 items 25 and 31 (pipe_capacity), hand-worked.

Item 31: the API RP 1111 burst branch is chosen by the D/t of the wall being
assessed. OD 12 in, design wall 0.5 in (D/t 24), assessed wall 0.3 in (D/t 40),
transition 30, SMYS/SMUS 65/77 ksi, Fd 0.72; f = 0.72 x 142,000 = 102,240 psi.
  thin  (D/t 40 > 30): 0.90 f t/(D - t) = 92,016 x 0.3/11.7 = 2,359.385 psi
  thick (former, by D/t 24): 0.45 f ln(12/11.4) = 46,008 x 0.0512933 = 2,359.902 psi

Item 25: a grade missing from the table keeps the pipe's own SMYS/SMTS. Former
behaviour replaced 65/77 ksi with A106 Gr C 35/70 ksi: on OD 12 in, wall 0.5 in,
Fd 0.72 the thin-wall burst 0.90 x 0.72 x (SMYS + SMTS) x 0.5/11.5 falls from
4,000.70 psi to 2,958.26 psi.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.structural.pipe_capacity.common.pipe_components import _grade_from_explicit
from digitalmodel.structural.pipe_capacity.custom.PipeCapacity import PipeCapacity

from tests.structural.pipe_capacity.test_pipe_capacity_custom import _make_api_rp_1111_cfg

SPEC = "API RP 1111-2009"


def _pc(wt, transition, **kw):
    cfg = _make_api_rp_1111_cfg(od=12.0, wt=wt, d_over_t_transition=transition, **kw)
    cfg["DesignFactors"][SPEC]["internal_pressure"]["Fd"] = 0.72
    return PipeCapacity(cfg)


def test_burst_branch_uses_the_assessed_wall():
    p = _pc(0.5, 30.0).evaluate_burst_pressure_API_RP_1111("Outer_Pipe", SPEC, 0, 0.3)
    assert p == pytest.approx(2359.385, abs=5e-4)
    thick = 0.45 * 0.72 * 142000 * math.log(12 / 11.4)
    assert thick == pytest.approx(2359.902, abs=5e-4)  # the former value


def test_fully_consumed_wall_has_zero_burst_capacity():
    # Corrosion allowance equal to the design wall leaves t = 0: ln(D/D) = 0.
    assert _pc(0.5, 30.0).evaluate_burst_pressure_API_RP_1111("Outer_Pipe", SPEC, 0, 0.0) == 0.0


def test_minimum_wall_round_trips_through_the_pressure_function():
    for p_i in (3000.0, 6000.0, 9000.0, 15000.0):
        pc = _pc(0.5, 30.0, p_internal=p_i, p_external=0.0)
        t_min = pc.evaluate_burst_minimum_thickness_API_RP_1111("Outer_Pipe", SPEC, 0)
        back = pc.evaluate_burst_pressure_API_RP_1111("Outer_Pipe", SPEC, 0, t_min)
        assert back == pytest.approx(p_i, rel=1e-9)


def test_unknown_grade_keeps_explicit_strengths():
    entry = _grade_from_explicit({"SMYS": 65000, "SMTS": 77000}, "Steel", "X65-custom")
    assert (entry["SMYS"], entry["SMUS"], entry["SMTS"]) == (65000, 77000, 77000)
    burst = 0.90 * 0.72 * (entry["SMYS"] + entry["SMUS"]) * 0.5 / 11.5
    assert burst == pytest.approx(4000.70, abs=5e-3)
    assert 0.90 * 0.72 * (35000 + 70000) * 0.5 / 11.5 == pytest.approx(2958.26, abs=5e-3)


def test_unknown_grade_without_strengths_is_refused():
    with pytest.raises(ValueError, match="not in the material table"):
        _grade_from_explicit({"Material": "Steel"}, "Steel", "X99")
