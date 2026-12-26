"""run_reel_lay reports the reeling-cycle ECA inputs on request (#5870).

Comparators:
- outer-fibre accumulated plastic strain by hand for an EPP section where
  every stage yields: ``(e1 - ey) + sum(|d e_i| - 2 ey)``;
- residual curvature against the EPP reverse-bend route
  ``reeling_cycle.residual_curvature_after_straightener`` when the aligner
  repeats the reel bend; out-of-straightness ``|kappa_res| L^2 / 8``.
Illustrative pipe, not a project case.
"""

from __future__ import annotations

import copy
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.pipelay.moment_curvature import TubeSection
from digitalmodel.pipelay.reeling_cycle import residual_curvature_after_straightener
from digitalmodel.pipelay.workflow import run_reel_lay

D, T, E, SY = 0.2731, 0.0191, 207e9, 448e6
R_REEL, R_AL, SPAN = 8.0, 10.0, 12.0
RO, EPS_Y = D / 2.0, SY / E

BASE = {
    "method": "Reel-Lay",
    "config": {"reel_core_radius_m": R_REEL,
               "residual_out_of_straightness_span_m": SPAN},
    "pipe": {"outer_diameter": D, "wall_thickness": T, "steel_density": 7850.0,
             "youngs_modulus": E, "smys": SY, "coating_thickness": 0.0,
             "coating_density": 0.0, "seawater_density": 1025.0},
}


def _run(**cycle):
    settings = copy.deepcopy(BASE)
    settings["config"].update(cycle)
    return run_reel_lay(settings)


def test_cycle_block_absent_unless_requested():
    out = _run()
    assert "reeling_cycle" not in out
    # The fixed-efficiency screen is unchanged: (1 - 0.95) / 8 = 0.00625 1/m.
    assert out["residual_curvature_1_per_m"] == pytest.approx(0.00625, rel=1e-12)


def test_accumulated_plastic_strain_by_hand_epp():
    ks = -0.01
    out = _run(cycle_aligner_radius_m=R_AL, cycle_straightener_curvature_1_per_m=ks)
    cyc = out["reeling_cycle"]
    e1, ea, es = RO / R_REEL, RO / R_AL, ks * RO
    hand = (e1 - EPS_Y) + (e1 - 2 * EPS_Y) + (ea - 2 * EPS_Y) + (ea - es - 2 * EPS_Y)
    assert hand == pytest.approx(0.0476632, rel=1e-5)
    assert cyc["accumulated_plastic_strain"] == pytest.approx(hand, rel=1e-12)
    assert cyc["peak_outer_fibre_nominal_strain"] == pytest.approx(e1, rel=1e-12)
    assert cyc["peak_stage"] == "reel_on"
    assert cyc["hardening_ratio"] == 0.0
    assert cyc["yield_stress_basis"] == "pipe.smys"


def test_residual_matches_epp_route_and_sagitta():
    ks = -0.02
    out = _run(cycle_aligner_radius_m=R_REEL, cycle_straightener_curvature_1_per_m=ks)
    cyc = out["reeling_cycle"]
    ref = residual_curvature_after_straightener(TubeSection(D, T, E, SY), 1.0 / R_REEL, ks)
    assert cyc["residual_curvature_1_per_m"] == pytest.approx(ref, rel=1e-9)
    assert cyc["out_of_straightness_m"] == pytest.approx(abs(ref) * SPAN**2 / 8.0, rel=1e-9)
    assert cyc["out_of_straightness_span_m"] == SPAN


def test_default_straightener_is_zero_residual():
    out = _run(cycle_aligner_radius_m=R_AL, cycle_hardening_ratio=np.int32(0))
    cyc = out["reeling_cycle"]
    assert "config.cycle_hardening_ratio" not in out["applied_defaults"]
    assert abs(cyc["residual_curvature_1_per_m"]) < 1e-9
    assert cyc["straightener_curvature_1_per_m"] == pytest.approx(
        cyc["zero_residual_straightener_curvature_1_per_m"], rel=1e-12)
    assert cyc["equivalent_straightener_efficiency"] == pytest.approx(1.0, abs=1e-7)


def test_hardening_keeps_peak_nominal_strain():
    out = _run(cycle_aligner_radius_m=R_AL)
    assert out["applied_defaults"]["config.cycle_hardening_ratio"] == 0.0
    epp = out["reeling_cycle"]
    hard = _run(cycle_aligner_radius_m=R_AL, cycle_hardening_ratio=0.05)["reeling_cycle"]
    assert hard["hardening_ratio"] == 0.05
    assert hard["peak_outer_fibre_nominal_strain"] == pytest.approx(
        epp["peak_outer_fibre_nominal_strain"], rel=1e-12)


BAD = [True, np.bool_(True), float("nan"), float("inf"), None, "10.0", 1 + 0j,
       timedelta(1), datetime(2026, 1, 1), np.ma.masked]


@pytest.mark.parametrize("key", ["cycle_aligner_radius_m", "cycle_hardening_ratio",
                                 "cycle_straightener_curvature_1_per_m"])
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_refuses_bad_values(key, bad):
    cycle = {"cycle_aligner_radius_m": R_AL, key: bad}
    with pytest.raises((TypeError, ValueError)) as err:
        _run(**cycle)
    assert key in str(err.value) and "Unknown" not in str(err.value)


@pytest.mark.parametrize("cycle", [
    {"cycle_aligner_radius_m": 0.0},
    {"cycle_aligner_radius_m": -10.0},
    {"cycle_aligner_radius_m": R_AL, "cycle_hardening_ratio": 1.0},
    {"cycle_aligner_radius_m": R_AL, "cycle_hardening_ratio": -0.1},
    {"cycle_hardening_ratio": 0.0},
    {"cycle_straightener_curvature_1_per_m": -0.02},
])
def test_refuses_out_of_domain_or_missing_aligner(cycle):
    with pytest.raises(ValueError) as err:
        _run(**cycle)
    assert "cycle_" in str(err.value) and "Unknown" not in str(err.value)



def test_router_writes_cycle_block_to_strict_json(tmp_path):
    import json

    from digitalmodel.pipelay.workflow import router

    settings = copy.deepcopy(BASE)
    settings["config"]["cycle_aligner_radius_m"] = 10  # int from YAML
    settings["outputs"] = {"directory": "out", "summary_json": "s.json"}
    cfg = router({"pipelay": settings, "_config_dir_path": str(tmp_path)})
    written = json.loads((tmp_path / "out" / "s.json").read_text())
    assert written["reeling_cycle"]["aligner_radius_m"] == 10.0
    assert written["reeling_cycle"]["peak_stage"] == "reel_on"
    assert cfg["pipelay"]["reeling_cycle"] == written["reeling_cycle"]
