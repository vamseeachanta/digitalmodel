"""Collapse-thickness solvers never return an infeasible bracket endpoint (#4277 item 5).

Comparators are closed-form upper bounds, not the solvers' own output:

* API RP 1111 shell form: p_c = p_y p_e / hypot(p_y, p_e) < p_y = 2 SMYS t/D.
  At the largest admissible wall t -> D/2, p_y -> SMYS, so the allowable
  DF_COLLAPSE * p_c is below 0.7 x 450 = 315 MPa. A 400 MPa demand has no
  feasible wall.
* DNV collapse cubic: the physical root is below the plastic pressure
  p_p = 2 fy alpha_fab t/D. At the solver's upper wall 0.45 D with
  fy = 65 ksi and alpha_fab = 1, p_p = 58,500 psi, far below the factored
  200,000 psi demand.
"""

import pytest

import digitalmodel.subsea.pipeline.pipeline_pressure  # noqa: F401  (import order)
from digitalmodel.subsea.pipeline import pipeline_pressure_workflow as workflow
from digitalmodel.subsea.pipeline.pipeline_pressure import api_collapse_pressure
from digitalmodel.structural.pipe_capacity.custom.PipeCapacity import DNVWallThickness

from .test_pipe_capacity_custom import _make_dnv_cfg


def test_api_collapse_sizing_rejects_demand_above_every_wall():
    assert workflow.DF_COLLAPSE * 450.0 == pytest.approx(315.0)
    with pytest.raises(ValueError, match="no wall"):
        workflow._min_wt_for_api_collapse(D=0.5, p_water=400.0, SMYS=450.0, E=207000.0, nu=0.3)


def test_api_collapse_sizing_returned_wall_passes_forward_check():
    t = workflow._min_wt_for_api_collapse(D=0.5, p_water=10.0, SMYS=450.0, E=207000.0, nu=0.3)
    allowable = workflow.DF_COLLAPSE * api_collapse_pressure(D=0.5, t=t, SMYS=450.0, E=207000.0, nu=0.3)
    assert allowable >= 10.0
    assert t < 0.25


def test_dnv_collapse_sizing_rejects_demand_above_every_wall():
    cfg = _make_dnv_cfg(od=12.0, wt=0.5, p_external=200000.0, p_min_internal=0.0)
    dnv = DNVWallThickness(cfg, "Outer_Pipe", 0, "DNV-OS-F101-2013")
    plastic_bound = 2.0 * 65000.0 * 1.0 * 0.45
    assert plastic_bound == pytest.approx(58500.0)
    with pytest.raises(ValueError, match="no wall"):
        dnv.get_collapse_minimum_thickness()


def test_dnv_collapse_sizing_rejects_unevaluable_collapse_pressure():
    cfg = _make_dnv_cfg(od=12.0, wt=0.5, p_external=3000.0, E=0.0)
    dnv = DNVWallThickness(cfg, "Outer_Pipe", 0, "DNV-OS-F101-2013")
    with pytest.raises(ValueError, match="no wall"):
        dnv.get_collapse_minimum_thickness()
