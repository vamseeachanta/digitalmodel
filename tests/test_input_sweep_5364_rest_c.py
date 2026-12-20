"""Inputs refused after the 20 Dec 2026 input sweep (#5364), remaining groups C.

Covers the vessel data client, the hull wastage screen, the parallel worker
count, the lifting-lug dynamic factor, the residual skill gain and the
three-mesh grid convergence. Each case in ``BAD`` returned a number, a zero or
a pass on main for a NaN or a negative input with no physical meaning; each
must now raise and name the input. ``VALID`` pins the results of valid inputs
to the values main returned, so the checks do not move a valid answer. Signed
inputs (signals, stresses, displacements, loads, solution values, tensions,
accelerations, timestamps, plotted values) are left alone; their rows are
marked harmless in ``docs/audits/input-sweep-2026-12-20.csv``.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.data_systems.data_procurement.vessel import client as vc
from digitalmodel.hull_wastage_screen import screen as hws
from digitalmodel.infrastructure.utils import parallel_processing as pp
from digitalmodel.lifting_lug import code_checks as ll
from digitalmodel.residual import skill as rs
from digitalmodel import verification as ver

NAN = math.nan

VESSEL = {"length": 200.0, "beam": 30.0, "drafts": [10.0, 12.5, 15.0]}
H3 = (1.0, 2.0, 4.0)
F3 = (1.0, 1.1, 1.5)

BAD = [
    ("morrish_kb draft", lambda: vc.morrish_kb(-10.0, 0.8, 0.86), "draft"),
    ("morrish_kb draft NaN", lambda: vc.morrish_kb(NAN, 0.8, 0.86), "draft"),
    ("morrish_kb cb", lambda: vc.morrish_kb(10.0, -0.8, 0.86), "cb"),
    ("morrish_kb cwp", lambda: vc.morrish_kb(10.0, 0.8, -0.86), "cwp"),
    ("morrish_kb cwp NaN", lambda: vc.morrish_kb(10.0, 0.8, NAN), "cwp"),
    ("longitudinal_gm length", lambda: vc.longitudinal_gm(-1.0, 1.0, 1.0, 1.0, 1.0), "length"),
    ("longitudinal_gm beam", lambda: vc.longitudinal_gm(1.0, -1.0, 1.0, 1.0, 1.0), "beam"),
    ("longitudinal_gm volume", lambda: vc.longitudinal_gm(1.0, 1.0, -1.0, 1.0, 1.0), "volume"),
    ("longitudinal_gm kb NaN", lambda: vc.longitudinal_gm(1.0, 1.0, 1.0, NAN, 1.0), "kb"),
    ("longitudinal_gm kg NaN", lambda: vc.longitudinal_gm(1.0, 1.0, 1.0, 1.0, NAN), "kg"),
    ("operating_draft default", lambda: vc.operating_draft(10.0, VESSEL, default=-20.0), "default"),
    ("operating_draft default NaN", lambda: vc.operating_draft(10.0, VESSEL, default=NAN), "default"),
    ("lower_bound_mm measured NaN", lambda: hws.lower_bound_mm(NAN, 0.5), "measured"),
    ("lower_bound_mm measured", lambda: hws.lower_bound_mm(-1.0, 0.5), "measured"),
    ("lower_bound_mm uncertainty NaN", lambda: hws.lower_bound_mm(10.0, NAN), "uncertainty"),
    ("lower_bound_mm uncertainty", lambda: hws.lower_bound_mm(10.0, -2.0), "uncertainty"),
    ("get_optimal_worker_count num_tasks", lambda: pp.get_optimal_worker_count(None, -5), "num_tasks"),
    ("get_optimal_worker_count num_tasks NaN", lambda: pp.get_optimal_worker_count(None, NAN), "num_tasks"),
    ("lift_dynamic_factor load", lambda: ll.lift_dynamic_factor(-50.0, 1.2), "static_hook_load_t"),
    ("lift_dynamic_factor load NaN", lambda: ll.lift_dynamic_factor(NAN, 1.2), "static_hook_load_t"),
    ("skill_gain rmse_after", lambda: rs.skill_gain(2.0, -1.0), "rmse_after"),
    ("skill_gain rmse_before", lambda: rs.skill_gain(-2.0, 1.0), "rmse_before"),
    ("skill_gain rmse_after NaN", lambda: rs.skill_gain(2.0, NAN), "rmse_after"),
    ("grid_convergence fs", lambda: ver.grid_convergence(H3, F3, fs=-1.25), "fs"),
    ("grid_convergence fs NaN", lambda: ver.grid_convergence(H3, F3, fs=NAN), "fs"),
]


@pytest.mark.parametrize("call, name", [(c, n) for _, c, n in BAD], ids=[i for i, _, _ in BAD])
def test_bad_input_is_refused(call, name):
    with pytest.raises(ValueError, match=name):
        call()


VALID = [
    ("morrish_kb", lambda: vc.morrish_kb(10.0, 0.8, 0.86), 5.232558139534884),
    ("longitudinal_gm", lambda: vc.longitudinal_gm(200.0, 30.0, 48000.0, 5.0, 12.0), 409.6666666666667),
    ("operating_draft given", lambda: vc.operating_draft(10.0, VESSEL), 10.0),
    ("operating_draft listed", lambda: vc.operating_draft(None, VESSEL), 15.0),
    ("operating_draft default", lambda: vc.operating_draft(None, {}, default=18.0), 18.0),
    ("lower_bound_mm", lambda: hws.lower_bound_mm(10.0, 0.5), 9.5),
    ("lower_bound_mm clamp", lambda: hws.lower_bound_mm(0.2, 0.5), 0.0),
    ("get_optimal_worker_count one task", lambda: pp.get_optimal_worker_count(None, 1), 1),
    ("lift_dynamic_factor given", lambda: ll.lift_dynamic_factor(50.0, 1.2)[0], 1.2),
    ("lift_dynamic_factor table", lambda: ll.lift_dynamic_factor(50.0, None, "offshore")[0], 1.3535533905932737),
    ("skill_gain", lambda: rs.skill_gain(2.0, 1.5), 0.5),
    ("grid_convergence gci", lambda: ver.grid_convergence(H3, F3).gci_fine_pct, 4.166666666666666),
]


@pytest.mark.parametrize("call, expected", [(c, e) for _, c, e in VALID], ids=[i for i, _, _ in VALID])
def test_valid_input_keeps_main_result(call, expected):
    assert call() == pytest.approx(expected, rel=1e-12)
