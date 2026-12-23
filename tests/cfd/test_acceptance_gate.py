"""CFD acceptance gate (#5909): balance closure, three-mesh GCI, V&V 20 comparison, range guard.

No solver runs here. The case tests read stored records only.
"""
from __future__ import annotations

import importlib
import json
import math
import sys
from pathlib import Path

import pytest

from digitalmodel.solvers.openfoam import acceptance_gate as ag

ROOT = Path(__file__).resolve().parents[2]
GATE_DOC = ROOT / "docs/domains/cfd/acceptance-gate"
MESH_TOPOLOGY = ROOT / "docs/api/cfd/cases/mesh_topology/results"
sys.path.insert(0, str(ROOT / "scripts/cfd"))
apply_gate = importlib.import_module("apply_acceptance_gate")

# de Vahl Davis (1983), mean Nusselt number of the square air cavity (Pr 0.71).
DVD_TABLE = [
    {"rayleigh": 1e3, "aspect_ratio": 1.0, "nusselt": 1.118},
    {"rayleigh": 1e4, "aspect_ratio": 1.0, "nusselt": 2.243},
    {"rayleigh": 1e5, "aspect_ratio": 1.0, "nusselt": 4.519},
    {"rayleigh": 1e6, "aspect_ratio": 1.0, "nusselt": 8.800},
]


# --------------------------------------------------------------------------- 1. balance closure

def test_balance_inside_the_case_type_limit_passes():
    # HT-01 coarse grid: hot wall 35.5506 W in, cold wall 35.4791 W out.
    r = ag.balance_check("natural_convection_cavity", inflow=35.5506, outflow=35.4791, recorded_pct=0.201123)
    assert r["status"] == "pass"
    assert r["imbalance_pct"] == pytest.approx(-0.201123, abs=1e-4)
    assert r["limit_pct"] == 0.5
    assert "HT-01" in r["limit_source"]


def test_balance_outside_the_case_type_limit_fails():
    # DC-07b cooler_balance fine grid: 1999 W of servers, 1406.49 W removed by the cooler.
    r = ag.balance_check("room_airflow", inflow=1999.0, outflow=1406.49, recorded_pct=-29.6403)
    assert r["status"] == "fail"
    assert r["imbalance_pct"] == pytest.approx(-29.6403, abs=1e-3)
    assert r["limit_pct"] == 1.0


def test_balance_without_a_stated_limit_fails():
    r = ag.balance_check("unlisted_case_type", inflow=1.0, outflow=1.0)
    assert r["status"] == "fail"
    assert "no stated balance limit" in r["reason"]


def test_balance_whose_record_disagrees_with_its_terms_fails():
    # The record says 0.2 % but its own terms give -29.6 %: a post-processing error.
    r = ag.balance_check("room_airflow", inflow=1999.0, outflow=1406.49, recorded_pct=0.2)
    assert r["status"] == "fail"
    assert "does not match its terms" in r["reason"]


@pytest.mark.parametrize("inflow,outflow", [(math.nan, 1.0), (1.0, math.inf), (0.0, 0.0), (-2.0, -2.0)])
def test_balance_with_missing_or_unusable_terms_fails(inflow, outflow):
    r = ag.balance_check("room_airflow", inflow=inflow, outflow=outflow)
    assert r["status"] == "fail"
    assert "missing" in r["reason"] or "positive" in r["reason"]


# --------------------------------------------------------------------------- 2. three-mesh GCI

def _hex_nusselt():
    rows = {lv: json.loads((MESH_TOPOLOGY / f"cavity/hex_{lv}.json").read_text(encoding="utf-8"))
            for lv in ("fine", "medium", "coarse")}
    h = [ag.representative_size(rows[lv]["mesh"]["cells"], 1.0, dims=2) for lv in ("fine", "medium", "coarse")]
    f = [rows[lv]["result"]["Nu_avg"] for lv in ("fine", "medium", "coarse")]
    return h, f


def test_gci_reproduces_the_mesh_topology_record():
    h, f = _hex_nusselt()
    stored = json.loads((MESH_TOPOLOGY / "gci.json").read_text(encoding="utf-8"))["cavity"]["gci"]["hex"]["Nu_avg"]
    r = ag.grid_check(h, f, formal_order=2.0)
    assert r["status"] == "pass"
    assert r["observed_order"] == pytest.approx(stored["p"], rel=1e-9)
    assert r["gci_fine_pct"] == pytest.approx(stored["gci_fine_pct"], rel=1e-9)
    assert r["extrapolated"] == pytest.approx(stored["f_ext"], rel=1e-12)
    assert r["u_num"] == pytest.approx(stored["gci_fine_pct"] / 100 * f[0], rel=1e-9)


def test_gci_refuses_a_triplet_whose_change_grows_with_refinement():
    # HT-01 Nusselt number, fine to coarse; cells 309 024, 161 920 and 80 640 in the same box.
    volume = 0.076 * 2.18 * 0.52
    h = [ag.representative_size(n, volume, dims=3) for n in (309024, 161920, 80640)]
    r = ag.grid_check(h, [4.68293, 4.67133, 4.66165])
    assert r["status"] == "fail"
    assert "no positive observed order" in r["reason"]
    assert r["u_num"] is None


def test_gci_refuses_an_oscillatory_triplet():
    r = ag.grid_check([1.0, 1.5, 2.25], [1.00, 1.10, 0.95])
    assert r["status"] == "fail"
    assert "oscillatory" in r["reason"]
    assert r["u_num"] is None


def test_gci_caps_an_order_above_the_scheme_and_warns_on_small_ratios():
    h = [1.0, 1.2, 1.44]
    f = [1 + 0.01 * x**3 for x in h]  # observed order 3, scheme order 2
    r = ag.grid_check(h, f, formal_order=2.0)
    assert r["status"] == "pass"
    assert r["observed_order"] == pytest.approx(3.0, rel=1e-9)
    assert r["gci_fine_capped_pct"] > r["gci_fine_pct"]
    assert r["u_num"] == pytest.approx(r["gci_fine_capped_pct"] / 100 * abs(f[0]), rel=1e-12)
    assert any("1.3" in w for w in r["warnings"])
    assert any("formal order" in w for w in r["warnings"])


def test_representative_size_follows_celik_eq_1():
    assert ag.representative_size(18225, 1.0, dims=2) == pytest.approx(1 / 135)
    assert ag.representative_size(1000, 8.0, dims=3) == pytest.approx(0.2)
    with pytest.raises(ValueError):
        ag.representative_size(0, 1.0, dims=3)


# --------------------------------------------------------------------------- 3. V&V 20 comparison

def test_validation_states_e_and_u_val():
    r = ag.validation_check(S=4.5287, D=4.519, u_num=0.0123, u_input=0.0, u_D=0.0226)
    assert r["status"] == "pass"
    assert r["E"] == pytest.approx(0.0097, abs=1e-12)
    assert r["u_val"] == pytest.approx(math.sqrt(0.0123**2 + 0.0226**2), rel=1e-12)
    assert r["model_error_interval"] == pytest.approx([0.0097 - 2 * r["u_val"], 0.0097 + 2 * r["u_val"]])
    assert r["model_error_resolved"] is False


def test_validation_flags_a_resolved_model_error():
    r = ag.validation_check(S=4.68293, D=5.85, u_num=0.01, u_input=0.0, u_D=0.1)
    assert r["model_error_resolved"] is True
    lo, hi = r["model_error_interval"]
    assert hi < 0
    assert r["E_pct_of_D"] == pytest.approx(100 * (4.68293 - 5.85) / 5.85)


def test_validation_is_withheld_without_a_numerical_uncertainty():
    r = ag.validation_check(S=4.68293, D=5.85, u_num=None, u_input=0.0, u_D=0.1)
    assert r["status"] == "withheld"
    assert "u_num" in r["reason"]


@pytest.mark.parametrize("u_input,u_D", [(None, 0.1), (0.0, None), (0.0, -0.1), (math.nan, 0.1)])
def test_validation_needs_every_uncertainty_stated(u_input, u_D):
    r = ag.validation_check(S=1.0, D=1.0, u_num=0.01, u_input=u_input, u_D=u_D)
    assert r["status"] == "fail"


def test_validation_fails_when_the_error_bound_exceeds_the_required_accuracy():
    r = ag.validation_check(S=1.05, D=1.0, u_num=0.01, u_input=0.0, u_D=0.01, required_abs=0.06)
    assert r["status"] == "fail"
    assert "required" in r["reason"]


# --------------------------------------------------------------------------- 4. range guard and baseline

def _dvd_guard(mode="refuse"):
    return ag.RangeGuard.from_training("de Vahl Davis Nu table", DVD_TABLE,
                                       inputs=("rayleigh", "aspect_ratio"), mode=mode)


def test_guard_inside_the_training_range_answers():
    g = _dvd_guard()
    assert g.ranges == {"rayleigh": (1e3, 1e6), "aspect_ratio": (1.0, 1.0)}
    r = g.check({"rayleigh": 1e5, "aspect_ratio": 1.0})
    assert r["status"] == "pass"
    assert r["outside"] == {}
    assert r["guard"] == "de Vahl Davis Nu table"


def test_guard_refuses_a_query_outside_the_training_range():
    g = _dvd_guard()
    with pytest.raises(ag.OutOfTrainingRange, match="rayleigh"):
        g.require({"rayleigh": 1e7, "aspect_ratio": 1.0})


def test_guard_refuses_a_query_outside_any_trained_dimension():
    # HT-01's Rayleigh number (8.4e5) is inside the table, but its cavity is 28.7 times taller than wide.
    g = _dvd_guard()
    r = g.check({"rayleigh": 8.35815e5, "aspect_ratio": 2.18 / 0.076})
    assert r["status"] == "fail"
    assert set(r["outside"]) == {"aspect_ratio"}


def test_guard_refuses_a_query_that_omits_a_trained_input_or_adds_an_untrained_one():
    g = _dvd_guard()
    assert g.check({"rayleigh": 1e5})["status"] == "fail"
    assert g.check({"rayleigh": 1e5, "aspect_ratio": 1.0, "prandtl": 7.0})["status"] == "fail"


def test_guard_in_flag_mode_warns_loudly_and_marks_the_answer():
    g = _dvd_guard(mode="flag")
    with pytest.warns(ag.OutOfTrainingRangeWarning, match="OUTSIDE TRAINING RANGE"):
        r = g.require({"rayleigh": 1e7, "aspect_ratio": 1.0})
    assert r["status"] == "flagged"


def test_baseline_must_be_the_full_solver_at_the_same_point():
    weak = ag.baseline_check(4.519, 4.5287, tolerance_pct=1.0, baseline_kind="training-set mean")
    assert weak["status"] == "fail"
    assert "weak baseline" in weak["reason"]
    strong = ag.baseline_check(4.519, 4.5287, tolerance_pct=1.0, baseline_kind=ag.STRONG_BASELINE)
    assert strong["status"] == "pass"
    assert strong["error_pct"] == pytest.approx(100 * (4.519 - 4.5287) / 4.5287)
    off = ag.baseline_check(4.519, 4.0, tolerance_pct=1.0, baseline_kind=ag.STRONG_BASELINE)
    assert off["status"] == "fail"


# --------------------------------------------------------------------------- the gate on stored cases

def test_gate_rejects_every_dc07b_record():
    rec = apply_gate.dc07b_case()
    assert rec["verdict"] == "rejected"
    bal = rec["checks"]["balance"]
    assert bal["status"] == "fail"
    assert len(bal["runs"]) == 8
    assert all(r["status"] == "fail" for r in bal["runs"])
    assert min(r["imbalance_pct"] for r in bal["runs"]) == pytest.approx(-29.6403, abs=1e-3)
    assert max(r["imbalance_pct"] for r in bal["runs"]) == pytest.approx(-1.10886, abs=1e-3)
    assert rec["checks"]["grid"]["status"] == "withheld"
    assert rec["checks"]["validation"]["status"] == "withheld"


def test_gate_accepts_the_mesh_topology_cavity():
    rec = apply_gate.mesh_topology_case()
    assert rec["verdict"] == "accepted", rec["reasons"]
    assert set(rec["checks"]["grid"]["quantities"]) == {"Nu_avg", "u_max", "v_max"}
    assert rec["checks"]["range_guard"]["status"] == "pass"


def test_gate_rejects_ht01_on_grid_convergence():
    rec = apply_gate.ht01_case()
    assert rec["verdict"] == "rejected"
    assert rec["checks"]["balance"]["status"] == "pass"
    assert rec["checks"]["grid"]["status"] == "fail"
    assert rec["checks"]["validation"]["status"] == "withheld"
    assert rec["checks"]["range_guard"]["status"] == "n/a"


def test_gate_refuses_a_case_without_a_grid_study():
    rec = ag.gate("X", "natural_convection_cavity",
                  runs=[{"name": "fine", "inflow": 1.0, "outflow": 1.0}], grid=None, validation=None)
    assert rec["verdict"] == "rejected"
    assert rec["checks"]["grid"]["status"] == "fail"


def test_a_failed_run_is_never_used_in_a_comparison():
    h, f = _hex_nusselt()
    rec = ag.gate("X", "natural_convection_cavity",
                  runs=[{"name": "fine", "inflow": 1.0, "outflow": 0.9}],
                  grid={"Nu_avg": {"h": h, "f": f}},
                  validation={"Nu_avg": {"D": 4.519, "u_input": 0.0, "u_D": 0.02}})
    assert rec["verdict"] == "rejected"
    assert rec["checks"]["grid"]["status"] == "withheld"
    assert rec["checks"]["validation"]["status"] == "withheld"
    assert all("E" not in q for q in rec["checks"]["validation"].get("quantities", {}).values())


def test_stored_verdicts_match_the_gate():
    stored = json.loads((GATE_DOC / "verdicts.json").read_text(encoding="utf-8"))
    assert stored == json.loads(json.dumps(apply_gate.all_cases()))
