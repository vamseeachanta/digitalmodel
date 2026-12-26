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
    r = ag.validation_check(S=4.5287, D=4.519, u_num=0.0123, u_input=0.0, u_D=0.0226,
                            reference_kind="experiment")
    assert r["status"] == "pass"
    assert r["E"] == pytest.approx(0.0097, abs=1e-12)
    assert r["u_val"] == pytest.approx(math.sqrt(0.0123**2 + 0.0226**2), rel=1e-12)
    assert r["model_error_interval"] == pytest.approx([0.0097 - 2 * r["u_val"], 0.0097 + 2 * r["u_val"]])
    assert r["model_error_resolved"] is False


def test_validation_flags_a_resolved_model_error():
    r = ag.validation_check(S=4.68293, D=5.85, u_num=0.01, u_input=0.0, u_D=0.1, reference_kind="experiment")
    assert r["model_error_resolved"] is True
    lo, hi = r["model_error_interval"]
    assert hi < 0
    assert r["E_pct_of_D"] == pytest.approx(100 * (4.68293 - 5.85) / 5.85)


def test_validation_is_withheld_without_a_numerical_uncertainty():
    r = ag.validation_check(S=4.68293, D=5.85, u_num=None, u_input=0.0, u_D=0.1, reference_kind="experiment")
    assert r["status"] == "withheld"
    assert "u_num" in r["reason"]


@pytest.mark.parametrize("u_input,u_D", [(None, 0.1), (0.0, None), (0.0, -0.1), (math.nan, 0.1)])
def test_validation_needs_every_uncertainty_stated(u_input, u_D):
    r = ag.validation_check(S=1.0, D=1.0, u_num=0.01, u_input=u_input, u_D=u_D, reference_kind="experiment")
    assert r["status"] == "fail"


def test_validation_fails_when_the_error_bound_exceeds_the_required_accuracy():
    r = ag.validation_check(S=1.05, D=1.0, u_num=0.01, u_input=0.0, u_D=0.01, required_abs=0.06,
                            reference_kind="experiment")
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


def test_gate_verifies_but_does_not_validate_the_mesh_topology_cavity():
    # de Vahl Davis (1983) is an extrapolated numerical solution: a code-to-code check, not an experiment.
    rec = apply_gate.mesh_topology_case()
    assert rec["verdict"] == "verified", rec["reasons"]
    assert rec["validated"] is False
    assert set(rec["checks"]["grid"]["quantities"]) == {"Nu_avg", "u_max", "v_max"}
    assert rec["checks"]["validation"]["status"] == ag.VERIFIED
    for q in rec["checks"]["validation"]["quantities"].values():
        assert q["model_error_resolved"] is None
        lo, hi = q["benchmark_difference_interval"]
        assert lo < 0 < hi
    assert rec["checks"]["range_guard"]["status"] == "pass"
    assert rec["checks"]["range_guard"]["baseline"]["baseline"] == pytest.approx(4.5287)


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


# --------------------------------------------------------------------------- review round 1 (second reader, 23 Dec)
# A fresh fixture per test. h = 1, 2, 4 and f = 10, 11, 15 give r = 2, differences 1 and 4, so p = log(4)/log(2) = 2;
# GCI fine = 1.25 * (1/10) / (2^2 - 1) = 4.1667 %, so u_num = 10 * 0.041667 = 1.25/3 = 0.41667.

def _fixture():
    runs = [dict(name=n, inflow=100, outflow=100) for n in ("fine", "medium", "coarse")]
    grid = dict(h=[1, 2, 4], f=[10, 11, 15], runs=["fine", "medium", "coarse"])
    val = dict(D=10, u_input=0, u_D=0, reference_kind="experiment")
    sur = dict(guard=ag.RangeGuard("q", {"x": (1, 1)}), query={"x": 1}, value=10, quantity="q",
               tolerance_pct=1, baseline_kind=ag.STRONG_BASELINE)
    return runs, grid, val, sur


def _gate(**changes):
    runs, grid, val, _ = _fixture()
    args = dict(runs=runs, grid={"q": grid}, validation={"q": val}, point={"x": 1})
    args.update(changes)
    return ag.gate("x=1", "natural_convection_cavity", **args)


def test_review_fixture_is_accepted_as_it_stands():
    rec = _gate()
    assert rec["verdict"] == "accepted", rec["reasons"]
    q = rec["checks"]["validation"]["quantities"]["q"]
    assert q["u_num"] == pytest.approx(1.25 / 3, rel=1e-12)
    assert q["model_error_interval"] == pytest.approx([-2.5 / 3, 2.5 / 3], rel=1e-12)


def test_a_numerical_benchmark_is_verification_not_validation():
    # Point 1: de Vahl Davis is an extrapolated numerical solution, not an experiment.
    _, _, val, _ = _fixture()
    rec = _gate(validation={"q": dict(val, reference_kind="numerical benchmark")})
    assert ag.EXPERIMENT == "experiment" and ag.NUMERICAL_BENCHMARK == "numerical benchmark"
    assert rec["verdict"] == "verified"
    assert rec["validated"] is False
    assert rec["checks"]["validation"]["status"] == ag.VERIFIED
    q = rec["checks"]["validation"]["quantities"]["q"]
    assert q["model_error_interval"] is None and q["model_error_resolved"] is None
    assert q["benchmark_difference_interval"] == pytest.approx([-2.5 / 3, 2.5 / 3], rel=1e-12)
    assert "not a physical validation" in q["reason"]


def test_a_reference_of_unstated_kind_fails():
    _, _, val, _ = _fixture()
    del val["reference_kind"]
    rec = _gate(validation={"q": val})
    assert rec["verdict"] == "rejected"
    assert "reference_kind" in rec["checks"]["validation"]["quantities"]["q"]["reason"]


def test_every_mesh_of_the_study_needs_its_own_passing_run():
    # Point 2: one balanced run must not clear three meshes.
    runs, grid, _, _ = _fixture()
    rec = _gate(runs=runs[:1])
    assert rec["verdict"] == "rejected"
    assert rec["checks"]["grid"]["status"] == "fail"
    assert "medium" in rec["checks"]["grid"]["quantities"]["q"]["reason"]
    no_link = dict(grid)
    del no_link["runs"]
    assert _gate(grid={"q": no_link})["verdict"] == "rejected"
    assert _gate(grid={"q": dict(grid, runs=["fine", "fine", "coarse"])})["verdict"] == "rejected"
    assert _gate(runs=runs + [dict(runs[0])])["verdict"] == "rejected"  # two runs named "fine"


def test_an_explicit_s_must_be_the_value_u_num_belongs_to():
    # Point 3: |E| + 2 u_num = |10 - 8| + 2 (1.25/3) = 2.833333 > 1, so the case fails; S = 8 must not rescue it.
    _, _, val, _ = _fixture()
    plain = _gate(validation={"q": dict(val, D=8, required_abs=1)})
    assert plain["verdict"] == "rejected"
    assert "2.833" in plain["checks"]["validation"]["quantities"]["q"]["reason"]
    swapped = _gate(validation={"q": dict(val, D=8, required_abs=1, S=8)})
    assert swapped["verdict"] == "rejected"
    assert "fine-grid value" in swapped["checks"]["validation"]["quantities"]["q"]["reason"]
    same = _gate(validation={"q": dict(val, S=10)})
    assert same["verdict"] == "accepted"


def test_a_grid_with_an_undefined_relative_gci_fails():
    # Point 4: f = 0, 1, 5 gives p = 2 but the fine value is 0, so the relative GCI divides by zero.
    r = ag.grid_check([1, 2, 4], [0, 1, 5])
    assert r["status"] == "fail"
    assert r["observed_order"] == pytest.approx(2.0, rel=1e-12)
    assert r["u_num"] is None
    _, grid, _, _ = _fixture()
    rec = _gate(grid={"q": grid, "z": dict(grid, f=[0, 1, 5])})
    assert rec["verdict"] == "rejected"
    assert rec["checks"]["grid"]["status"] == "fail"


def test_every_grid_quantity_is_validated_or_named_a_diagnostic():
    _, grid, val, _ = _fixture()
    z = dict(grid, f=[20, 22, 30])  # differences 2 and 8: p = 2, monotone
    rec = _gate(grid={"q": grid, "z": z})
    assert rec["verdict"] == "rejected"
    assert "z" in rec["checks"]["validation"]["reason"]
    diag = _gate(grid={"q": grid, "z": z}, diagnostics=("z",))
    assert diag["verdict"] == "accepted", diag["reasons"]
    assert diag["checks"]["grid"]["diagnostics"] == ["z"]
    both = _gate(grid={"q": grid, "z": z}, validation={"q": val, "z": dict(val, D=20)}, diagnostics=("z",))
    assert both["verdict"] == "rejected"


@pytest.mark.parametrize("limit", [math.nan, math.inf, -1.0, "1"])
def test_a_required_accuracy_must_be_finite_and_nonnegative(limit):
    # Point 5: NaN compares false, so a NaN limit used to pass.
    _, _, val, _ = _fixture()
    rec = _gate(validation={"q": dict(val, D=8, required_abs=limit)})
    assert rec["verdict"] == "rejected"
    assert "required_abs" in rec["checks"]["validation"]["quantities"]["q"]["reason"]


def test_the_baseline_is_the_solver_record_of_the_same_quantity_and_point():
    # Point 6: the table says 8, the case's fine solver says 10: 100 (8 - 10) / 10 = -20 %, outside 1 %.
    _, _, _, sur = _fixture()
    rec = _gate(surrogate=dict(sur, value=8))
    assert rec["verdict"] == "rejected"
    base = rec["checks"]["range_guard"]["baseline"]
    assert base["baseline"] == 10
    assert base["error_pct"] == pytest.approx(-20.0, rel=1e-12)
    detached = _gate(surrogate=dict(sur, value=8, solver_value=8))  # a scalar that contradicts the record
    assert detached["verdict"] == "rejected"
    assert "contradicts" in detached["checks"]["range_guard"]["baseline"]["reason"]
    close = _gate(surrogate=dict(sur, value=10.05))  # +0.5 %
    assert close["verdict"] == "accepted", close["reasons"]


def test_the_baseline_is_withheld_when_the_match_cannot_be_established():
    _, _, _, sur = _fixture()
    no_quantity = dict(sur)
    del no_quantity["quantity"]
    rec = _gate(surrogate=no_quantity)
    assert rec["verdict"] == "rejected"
    assert rec["checks"]["range_guard"]["status"] == "withheld"
    assert _gate(surrogate=dict(sur, quantity="nope"))["checks"]["range_guard"]["status"] == "withheld"
    assert _gate(surrogate=sur, point=None)["checks"]["range_guard"]["status"] == "withheld"
    other_point = _gate(surrogate=dict(sur, query={"x": 1}), point={"x": 2})
    assert other_point["checks"]["range_guard"]["status"] == "fail"


# --------------------------------------------------------------------------- unusual inputs

def test_numpy_integer_and_float32_inputs_are_numbers():
    np = pytest.importorskip("numpy")
    r = ag.balance_check("natural_convection_cavity", inflow=np.int32(100), outflow=np.int64(100))
    assert r["status"] == "pass"
    assert ag.representative_size(np.int32(18225), 1.0, dims=2) == pytest.approx(1 / 135)
    assert ag.grid_check(np.array([1, 2, 4], dtype=np.int32), np.array([10, 11, 15], dtype=np.int32))["status"] == "pass"
    assert ag.validation_check(np.float32(10), np.int32(10), 0.1, np.int32(0), np.int32(0),
                               reference_kind="experiment")["status"] == "pass"
    assert ag.RangeGuard("q", {"x": (1, 1)}).check({"x": np.int32(1)})["status"] == "pass"
    assert ag.balance_check("natural_convection_cavity", inflow=np.bool_(True), outflow=1.0)["status"] == "fail"
    json.dumps(ag.grid_check(np.array([1, 2, 4], dtype=np.int32), [10, 11, 15]))  # the record serialises


@pytest.mark.parametrize("f", [None, [math.nan] * 3, [10, None, 15], [10, 11], "abc"])
def test_a_missing_or_nan_grid_column_fails_without_crashing(f):
    r = ag.grid_check([1, 2, 4], f)
    assert r["status"] == "fail"
    assert r["u_num"] is None


def test_a_fully_missing_column_in_the_case_fails_without_crashing():
    runs, grid, _, _ = _fixture()
    no_f = dict(grid)
    del no_f["f"]
    assert _gate(grid={"q": no_f})["verdict"] == "rejected"
    nameless = [dict(r) for r in runs]
    del nameless[1]["name"]
    assert _gate(runs=nameless)["verdict"] == "rejected"
    no_outflow = [{k: v for k, v in r.items() if k != "outflow"} for r in runs]
    assert _gate(runs=no_outflow)["checks"]["balance"]["status"] == "fail"


@pytest.mark.parametrize("tol", [math.nan, -1.0, None])
def test_a_baseline_tolerance_must_be_finite_and_nonnegative(tol):
    r = ag.baseline_check(10.0, 10.0, tolerance_pct=tol, baseline_kind=ag.STRONG_BASELINE)
    assert r["status"] == "fail"


# --------------------------------------------------------------------------- review round 2 (second reader, 23 Dec)

def test_a_numpy_string_cannot_link_two_meshes_to_one_run():
    # Point 1: np.str_("fine") == "fine" but its repr differs, so a repr count saw three distinct runs.
    np = pytest.importorskip("numpy")
    runs, grid, _, _ = _fixture()
    links = ["fine", np.str_("fine"), "coarse"]
    rec = _gate(runs=[runs[0], runs[2]], grid={"q": dict(grid, runs=links)})
    assert rec["verdict"] == "rejected"
    assert rec["validated"] is False
    assert "distinct" in rec["checks"]["grid"]["quantities"]["q"]["reason"]
    # The same defect on any NumPy version (1.x prints np.str_ like str): a str subclass with its own repr.
    class Name(str):
        def __repr__(self):
            return f"Name({str.__repr__(self)})"
    rec = _gate(runs=[runs[0], runs[2]], grid={"q": dict(grid, runs=["fine", Name("fine"), "coarse"])})
    assert rec["verdict"] == "rejected"
    assert "distinct" in rec["checks"]["grid"]["quantities"]["q"]["reason"]
    # The same names given as NumPy strings, or as a NumPy array, are a valid link.
    np_links = [np.str_(n) for n in ("fine", "medium", "coarse")]
    assert _gate(grid={"q": dict(grid, runs=np_links)})["verdict"] == "accepted"
    assert _gate(grid={"q": dict(grid, runs=np.array(["fine", "medium", "coarse"]))})["verdict"] == "accepted"
    # A non-string name fails before the count, whatever the other names are.
    for bad in (["fine", None, "coarse"], ["fine", 1, "coarse"], ["fine", "", "coarse"]):
        assert _gate(grid={"q": dict(grid, runs=bad)})["verdict"] == "rejected"


def test_a_mix_of_experiment_and_benchmark_comparisons_is_rejected():
    # Point 2: q against an experiment, z against a numerical benchmark. Both differences are zero:
    # q: E = 10 - 10 = 0; z: h = 1, 2, 4 and f = 20, 22, 30 give differences 2 and 8, p = 2, E = 20 - 20 = 0.
    _, grid, val, _ = _fixture()
    rec = _gate(grid={"q": grid, "z": dict(grid, f=[20, 22, 30])},
                validation={"q": val, "z": dict(val, D=20, reference_kind=ag.NUMERICAL_BENCHMARK)})
    assert rec["verdict"] == "rejected"
    assert rec["validated"] is False
    v = rec["checks"]["validation"]
    assert v["status"] == "fail"
    assert "no experimental evidence" not in v["reason"]
    assert "experiment for q" in v["reason"] and "numerical benchmark for z" in v["reason"]
    assert v["quantities"]["q"]["status"] == "pass" and v["quantities"]["q"]["E"] == 0
    assert v["quantities"]["z"]["status"] == ag.VERIFIED and v["quantities"]["z"]["E"] == 0
    # Benchmark-only cases stay verified, experiment-only cases stay accepted.
    only_bench = _gate(grid={"q": grid, "z": dict(grid, f=[20, 22, 30])},
                       validation={"q": dict(val, reference_kind=ag.NUMERICAL_BENCHMARK),
                                   "z": dict(val, D=20, reference_kind=ag.NUMERICAL_BENCHMARK)})
    assert only_bench["verdict"] == "verified"
    only_exp = _gate(grid={"q": grid, "z": dict(grid, f=[20, 22, 30])}, validation={"q": val, "z": dict(val, D=20)})
    assert only_exp["verdict"] == "accepted", only_exp["reasons"]


def test_a_missing_query_and_an_empty_point_are_not_the_same_point():
    # Point 3: no query, point {} and a guard with no trained input all used to pass vacuously.
    _, _, _, sur = _fixture()
    no_query = dict(sur)
    del no_query["query"]
    rec = _gate(point={}, surrogate=dict(no_query, guard=ag.RangeGuard("q", {})))
    assert rec["verdict"] == "rejected"
    assert rec["checks"]["range_guard"]["status"] in ("withheld", "fail")
    assert "error_pct" not in rec["checks"]["range_guard"]["baseline"]
    # Each gap alone also stops the comparison.
    assert _gate(surrogate=no_query)["checks"]["range_guard"]["status"] == "withheld"
    assert _gate(surrogate=dict(sur, query={}))["checks"]["range_guard"]["status"] == "withheld"
    assert _gate(surrogate=dict(sur, query=None))["checks"]["range_guard"]["status"] == "withheld"
    assert _gate(point={})["verdict"] == "accepted"  # no surrogate: the point is not needed
    assert _gate(surrogate=sur, point={})["checks"]["range_guard"]["status"] == "withheld"
    assert _gate(surrogate=dict(sur, guard=ag.RangeGuard("q", {})))["checks"]["range_guard"]["status"] == "withheld"
    # The public guard does not pass an empty training range or an empty or missing query either.
    assert ag.RangeGuard("q", {}).check({})["status"] == "fail"
    assert ag.RangeGuard("q", {"x": (1, 1)}).check({})["status"] == "fail"
    assert ag.RangeGuard("q", {"x": (1, 1)}).check(None)["status"] == "fail"
    assert ag.RangeGuard("q", {"x": (math.nan, 2)}).check({"x": 1})["status"] == "fail"


@pytest.mark.parametrize("limit", [math.nan, math.inf, -1.0, None, "0.5"])
def test_a_balance_limit_must_be_finite_and_nonnegative(limit):
    # Point 4: 100 (0 - 100) / 100 = -100 %, and abs(-100) > nan is False, so a NaN limit passed it.
    limits = {"x": ag.BalanceLimit("energy", limit, "test")}
    r = ag.balance_check("x", 100, 0, limits=limits)
    assert r["status"] == "fail"
    assert "limit" in r["reason"]
    assert ag.balance_check("x", 100, 100, limits=limits)["status"] == "fail"  # even a closed balance


def test_a_balance_limit_that_is_not_a_balance_limit_fails():
    assert ag.balance_check("x", 100, 100, limits={"x": 0.5})["status"] == "fail"
    assert ag.balance_check("x", 100, 100, limits={"x": ag.BalanceLimit("energy", 0, "test")})["status"] == "pass"


def test_every_record_serialises_with_numpy_inputs():
    np = pytest.importorskip("numpy")
    i32 = np.int32
    for rec in (ag.balance_check("natural_convection_cavity", i32(100), i32(100), recorded_pct=np.float32(0)),
                ag.grid_check(np.array([1, 2, 4], dtype=np.int32), np.array([10, 11, 15], dtype=np.int32),
                              formal_order=i32(2)),
                ag.validation_check(i32(10), i32(10), np.float32(0.5), i32(0), i32(0), k=i32(2), required_abs=i32(3),
                                    reference_kind=np.str_("experiment")),
                ag.baseline_check(i32(10), i32(10), i32(1), ag.STRONG_BASELINE),
                ag.RangeGuard("q", {"x": (i32(1), i32(2))}).check({"x": i32(1)})):
        json.dumps(rec, allow_nan=False)
    runs = [dict(name=np.str_(n), inflow=i32(100), outflow=i32(100)) for n in ("fine", "medium", "coarse")]
    grid = dict(h=np.array([1, 2, 4], dtype=np.int32), f=np.array([10, 11, 15], dtype=np.int32),
                runs=np.array(["fine", "medium", "coarse"]))
    sur = dict(guard=ag.RangeGuard("q", {"x": (i32(1), i32(1))}), query={"x": i32(1)}, value=i32(10), quantity="q",
               tolerance_pct=i32(1), baseline_kind=ag.STRONG_BASELINE)
    rec = ag.gate("x=1", "natural_convection_cavity", runs, grid={"q": grid},
                  validation={"q": dict(D=i32(10), u_input=i32(0), u_D=i32(0), reference_kind="experiment")},
                  surrogate=sur, point={"x": i32(1)})
    assert rec["verdict"] == "accepted", rec["reasons"]
    json.dumps(rec, allow_nan=False)

# Independent checks of rejection paths and inclusive limits.


@pytest.mark.parametrize("fs", [True, "1.25", None])
def test_grid_safety_factor_must_be_numeric(fs):
    # Celik et al. (2008), Table 1, column 1. The default factor gives 2.2 % to one decimal.
    h = [ag.representative_size(n, 1, 2) for n in (18000, 8000, 4500)]
    f = [6.063, 5.972, 5.863]
    assert round(ag.grid_check(h, f)["gci_fine_pct"], 1) == 2.2
    result = ag.grid_check(h, f, fs=fs)
    assert result["status"] == "fail"
    assert result["u_num"] is None


def test_an_index_is_not_a_grid_column():
    _, grid, _, _ = _fixture()
    column = {10: None, 11: None, 15: None}
    assert _gate(grid={"q": dict(grid, f=column)})["verdict"] == "rejected"


@pytest.mark.parametrize("value", [True, "1", None, 10**400])
def test_training_cannot_turn_invalid_samples_into_bounds(value):
    with pytest.raises(ValueError, match="x"):
        ag.RangeGuard.from_training("q", [{"x": value}], ["x"])


def test_guard_cannot_use_mapping_keys_as_bounds():
    guard = ag.RangeGuard("q", {"x": {0: None, 2: None}})
    assert guard.check({"x": 1})["status"] == "fail"


def test_diagnostic_cannot_supply_the_baseline():
    _, grid, _, sur = _fixture()
    rec = _gate(grid={"q": grid, "z": grid}, diagnostics=("z",), surrogate=dict(sur, quantity="z"))
    assert rec["verdict"] == "rejected"
    assert "error_pct" not in rec["checks"]["range_guard"]["baseline"]


def test_coverage_factor_reaches_the_case_verdict():
    # The fixture gives u_num = 1.25/3. At k=3 the bound is 1.25, above 1.
    _, _, val, _ = _fixture()
    rec = _gate(validation={"q": dict(val, k=3, required_abs=1)})
    assert rec["verdict"] == "rejected"
    assert rec["checks"]["validation"]["quantities"]["q"]["model_error_interval"] == pytest.approx([-1.25, 1.25])


@pytest.mark.parametrize("field", ["runs", "grid", "validation", "surrogate", "diagnostics"])
def test_malformed_case_sections_do_not_crash_the_gate(field):
    assert _gate(**{field: True})["verdict"] == "rejected"


@pytest.mark.parametrize("key", [None, True, " "])
def test_unnamed_evidence_cannot_validate_a_case(key):
    runs, grid, val, _ = _fixture()
    assert _gate(grid={key: grid}, validation={key: val})["verdict"] == "rejected"
    assert ag.gate(key, "room_airflow", runs, {"q": grid}, {"q": val})["verdict"] == "rejected"


def test_balance_limit_requires_a_quantity_and_source():
    limits = {"x": ag.BalanceLimit("", 1, None)}
    assert ag.balance_check("x", 100, 100, limits=limits)["status"] == "fail"
    assert ag.balance_check("x", 100, 100, limits=True)["status"] == "fail"


def test_balance_and_baseline_limits_include_equality():
    # Room airflow permits 1 %. The stored magnitude can differ by 0.005 percentage points.
    assert ag.balance_check("room_airflow", 1, 1.01)["status"] == "pass"
    assert ag.balance_check("room_airflow", 100, 99, 0.995)["status"] == "pass"
    assert ag.balance_check("room_airflow", 100, 99, 0.9949)["status"] == "fail"
    assert ag.baseline_check(1.01, 1, 1, ag.STRONG_BASELINE)["status"] == "pass"
    assert ag.baseline_check(1.010001, 1, 1, ag.STRONG_BASELINE)["status"] == "fail"


def test_validation_bound_includes_equality():
    # Independent uncertainty components of 0.03 and 0.04 give u_val = 0.05.
    r = ag.validation_check(1.1, 1, .03, .04, 0, required_abs=.2, reference_kind=ag.EXPERIMENT)
    assert r["status"] == "pass"
    assert r["model_error_resolved"] is False


def test_validation_does_not_lose_tiny_uncertainty():
    r = ag.validation_check(1, 1, 1e-200, 0, 0, required_abs=0, reference_kind=ag.EXPERIMENT)
    assert r["status"] == "fail"
    assert r["u_val"] == 1e-200


@pytest.mark.parametrize("s,d,u", [(1e308, -1e308, 0), (1, 1, 1e308), (1, 1e-310, 0)])
def test_validation_cannot_pass_an_unrepresentable_result(s, d, u):
    r = ag.validation_check(s, d, u, 0, 0, reference_kind=ag.EXPERIMENT)
    assert r["status"] == "fail"
    json.dumps(r, allow_nan=False)


@pytest.mark.parametrize("value", [10**400, math.nan, math.inf])
def test_nonfinite_balance_diagnostics_are_writable(value):
    r = ag.balance_check("room_airflow", 100, value)
    assert r["status"] == "fail"
    json.dumps(r, allow_nan=False)


def test_extreme_grids_do_not_crash_or_report_zero_uncertainty():
    for h, f, order in (([1, 2, 4], [10, 11, 15], 1e-300),
                        ([1e-300, 2, 4], [10, 11, 15], 2),
                        ([1, 2, 4], [1e-323, 1.5e-323, 3.5e-323], 2)):
        r = ag.grid_check(h, f, formal_order=order)
        assert r["status"] == "fail"
        assert r["u_num"] is None


def test_representative_size_cannot_return_zero_for_positive_volume():
    # Cube root of 5e-324 / 10 is representable, even though the quotient underflows.
    assert ag.representative_size(10, 5e-324) == pytest.approx(math.cbrt(5e-324) / math.cbrt(10), abs=0, rel=1e-12)
    with pytest.raises(ValueError):
        ag.representative_size(10**400, 1)


def test_large_integer_rounding_cannot_create_exact_agreement():
    n = 10**30
    limits = {"x": ag.BalanceLimit("mass", 0, "test")}
    assert ag.balance_check("x", n, n + 1, limits=limits)["status"] == "fail"
    assert ag.baseline_check(n + 1, n, 0, ag.STRONG_BASELINE)["status"] == "fail"
    r = ag.validation_check(n + 1, n, 0, 0, 0, required_abs=0, reference_kind=ag.EXPERIMENT)
    assert r["status"] == "fail"


def test_rejected_numpy_bool_can_be_written_as_a_diagnostic():
    np = pytest.importorskip("numpy")
    r = ag.balance_check("room_airflow", np.bool_(True), 1)
    assert r["status"] == "fail"
    json.dumps(r, allow_nan=False)


def test_rounded_balance_at_both_limits():
    # 100 * (1.005 - 1) / 1 = 0.5 %, exactly 0.005 percentage points from 0.505.
    r = ag.balance_check("natural_convection_cavity", 1, 1.005, .505)
    assert r["status"] == "pass"


def test_solver_point_match_includes_the_relative_limit():
    _, _, _, sur = _fixture()
    assert _gate(surrogate=sur, point={"x": 1.000000001})["verdict"] == "accepted"
    assert _gate(surrogate=sur, point={"x": 1.0000000011})["verdict"] == "rejected"


def test_an_out_of_range_query_never_reports_a_passing_baseline():
    _, _, _, sur = _fixture()
    rec = _gate(surrogate=dict(sur, query={"x": 2}), point={"x": 2})
    assert rec["verdict"] == "rejected"
    check = rec["checks"]["range_guard"]
    assert check["status"] == "fail"
    assert check["baseline"]["status"] == "withheld"
    assert "error_pct" not in check["baseline"]


@pytest.mark.parametrize("k", [1, 0.01, 1e-300, math.nextafter(2, 0)])
def test_case_cannot_lower_the_coverage_factor(k):
    # At the gate minimum the fixture needs 2 * (1.25 / 3) = 5/6, above 0.5.
    _, _, val, _ = _fixture()
    rec = _gate(validation={"q": dict(val, k=k, required_abs=0.5)})
    assert rec["verdict"] == "rejected"
    assert "coverage factor" in rec["checks"]["validation"]["quantities"]["q"]["reason"]
    for kind in (ag.EXPERIMENT, ag.NUMERICAL_BENCHMARK):
        result = ag.validation_check(10, 10, 1.25 / 3, 0, 0, k=k, reference_kind=kind)
        assert result["status"] == "fail"


def test_coverage_and_accuracy_limits_are_inclusive():
    _, _, val, _ = _fixture()
    assert _gate(validation={"q": dict(val, k=2, required_abs=0.5)})["verdict"] == "rejected"
    for k in (2, 3):
        limit = k * 1.25 / 3
        assert _gate(validation={"q": dict(val, k=k, required_abs=limit)})["verdict"] == "accepted"
        below = math.nextafter(limit, 0)
        assert _gate(validation={"q": dict(val, k=k, required_abs=below)})["verdict"] == "rejected"
    r = ag.validation_check(1.3, 1, .1, 0, 0, k=3, required_abs=.6, reference_kind=ag.EXPERIMENT)
    assert r["status"] == "pass"
    assert r["model_error_interval"] == [0, .6]


@pytest.mark.parametrize("s,u", [(1, 1e-200), (1e-200, .5)])
def test_no_margin_for_a_small_positive_error_or_uncertainty(s, u):
    # One term fills the entire allowance. The other is positive in both cases.
    r = ag.validation_check(s, 0, u, 0, 0, required_abs=1, reference_kind=ag.EXPERIMENT)
    assert r["status"] == "fail"


@pytest.mark.parametrize("fs", [1e-300, 1, math.nextafter(1.25, 0)])
def test_grid_cannot_reduce_the_three_mesh_safety_factor(fs):
    # Celik et al. (2008), eq. 7. For r = p = 2 and a unit change, u_num >= 1.25 / 3.
    r = ag.grid_check([1, 2, 4], [10, 11, 15], fs=fs)
    assert r["status"] == "fail"
    assert r["u_num"] is None


def test_binary_text_cannot_supply_mesh_sizes():
    _, grid, _, _ = _fixture()
    rec = _gate(grid={"q": dict(grid, h=bytearray([1, 2, 4]))})
    assert rec["verdict"] == "rejected"
    json.dumps(rec, allow_nan=False)


def test_binary_text_cannot_supply_numeric_bounds():
    # The two character codes 65 and 90 would allow x = 80.
    guard = ag.RangeGuard("q", {"x": b"AZ"})
    result = guard.check({"x": 80})
    assert result["status"] == "fail"
    json.dumps(result, allow_nan=False)


def test_baseline_kind_must_be_a_string():
    np = pytest.importorskip("numpy")
    _, _, _, sur = _fixture()
    rec = _gate(surrogate=dict(sur, baseline_kind=np.array([ag.STRONG_BASELINE])))
    assert rec["verdict"] == "rejected"
