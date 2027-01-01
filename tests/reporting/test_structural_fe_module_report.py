# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#3324)."""

import hashlib
import importlib.util
import json
import datetime
import math
from pathlib import Path

import numpy as np

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_structural_fe_module_report.py"
REPORT = ROOT / "docs/reports/modules/structural_fe"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")

# Closed form for the synthetic beam: E 200 GPa, solid 60 x 100 mm, L 2.0 m.
EI = 2.0e11 * 0.06 * 0.10**3 / 12  # 1.0e6 N m^2
C_OVER_I = 0.05 / 5.0e-6


def builder():
    spec = importlib.util.spec_from_file_location("structural_fe_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_oracle(data):
    i = data["inputs"]
    assert (i["E_pa"], i["b_m"], i["h_m"], i["length_m"]) == (2.0e11, 0.06, 0.10, 2.0)
    assert (i["tip_force_n"], i["tip_moment_nm"], i["sigma_y_pa"]) == (1000.0, 500.0, 355e6)
    f, m = data["tip_force"], data["tip_moment"]
    assert f["max_stress"] == pytest.approx(1000.0 * 2.0 * C_OVER_I, rel=1e-9)
    assert f["max_displacement"] == pytest.approx(1000.0 * 8.0 / (3 * EI), rel=1e-9)
    assert f["min_safety_factor"] == pytest.approx(355e6 / 20e6, rel=1e-9)
    assert m["max_stress"] == pytest.approx(500.0 * C_OVER_I, rel=1e-9)
    assert m["max_displacement"] == pytest.approx(500.0 * 4.0 / (2 * EI), rel=1e-9)
    for row in data["stress_mesh"]:
        assert row["max_stress"] == pytest.approx(20e6, rel=1e-9)
        assert row["max_displacement"] == pytest.approx(1000.0 * 8.0 / (3 * EI), rel=1e-9)
    for rows, k_factor in ((data["fixed_free"], 2.0), (data["pinned_pinned"], 1.0)):
        euler = math.pi**2 * EI / (k_factor * 2.0) ** 2
        for row in rows:
            # Stored values carry 10 significant figures.
            assert row["euler_reference_load"] == pytest.approx(euler, rel=1e-9)
            assert row["euler_relative_error"] == pytest.approx(
                abs(row["first_critical_load"] - euler) / euler, rel=1e-6, abs=1e-9)
        # Eight elements bring both columns within 0.01 % of Euler.
        assert rows[-1]["euler_relative_error"] < 1e-4


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["tip_force"]["max_stress"] *= 1.01
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text


def test_buckling_rows_ignore_eigen_round_off(monkeypatch):
    """#6946: an aarch64 runner moved the stored Euler error in its 7th figure.

    A relative change of 2e-12 in the eigenvalue (LAPACK round-off) must not
    change the stored rows: the error is derived from the stored loads.
    """
    from digitalmodel.structural.fe import elastic_buckling_workflow

    module = builder()
    reference = module.calculate()
    router = elastic_buckling_workflow.router

    def perturbed(cfg):
        result = router(cfg)
        block = result["elastic_buckling"]
        load = block["first_critical_load"] * (1.0 + 2e-12)
        block["first_critical_load"] = load
        euler = block["euler_reference_load"]
        block["euler_relative_error"] = abs(load - euler) / euler
        return result

    monkeypatch.setattr(elastic_buckling_workflow, "router", perturbed)
    shifted = module.calculate()
    for key in ("fixed_free", "pinned_pinned"):
        assert shifted[key] == reference[key], key
    for rows in (reference["fixed_free"], reference["pinned_pinned"]):
        for row in rows:
            first, euler = row["first_critical_load"], row["euler_reference_load"]
            assert row["euler_relative_error"] == float(f"{abs(first - euler) / euler:.10g}")


def _meaningful_figures(row):
    """Figures of the derived error that the stored 10-figure loads support."""
    first, euler = row["first_critical_load"], row["euler_reference_load"]
    half_unit = sum(0.5 * 10.0 ** (math.floor(math.log10(v)) - 9) for v in (first, euler))
    return math.floor(-math.log10(half_unit / abs(first - euler)))


def test_report_text_states_errors_are_derived_from_stored_loads():
    """#6968 read: the errors are not workflow outputs and not unrounded."""
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert "keeps the workflow outputs to 10 significant figures" not in text
    assert "unrounded results" not in text
    assert "Each relative error is computed from those stored loads" in text
    # 616851.5459 - 616850.2751 = 1.2708 N, each load known to +/- 5e-5 N.
    assert _meaningful_figures(data["fixed_free"][-1]) == 4
    assert "about four for the eight-element fixed-free column" in text
    assert "differ by 1.2708 N" in text


BAD_LOADS = [
    float("nan"), float("inf"), -616851.5459, 0.0, None, True, np.bool_(True),
    np.timedelta64(616851, "s"), datetime.timedelta(seconds=1), datetime.datetime(2026, 12, 25),
    complex(616851.5459, 0.0), "616851.5459", "6168x1", np.ma.masked, np.float64("nan"),
]


@pytest.mark.parametrize("key", ["first_critical_load", "euler_reference_load"])
@pytest.mark.parametrize("value", BAD_LOADS, ids=repr)
def test_buckling_rows_refuse_bad_loads(monkeypatch, key, value):
    from digitalmodel.structural.fe import elastic_buckling_workflow

    module = builder()
    router = elastic_buckling_workflow.router

    def bad(cfg):
        result = router(cfg)
        result["elastic_buckling"][key] = value
        return result

    monkeypatch.setattr(elastic_buckling_workflow, "router", bad)
    with pytest.raises((TypeError, ValueError)):
        module.calculate()


@pytest.mark.parametrize("cast", [np.float32, np.float64, np.int64, int])
def test_buckling_rows_accept_numpy_and_integer_loads(monkeypatch, cast):
    from digitalmodel.structural.fe import elastic_buckling_workflow

    module = builder()
    router = elastic_buckling_workflow.router

    def typed(cfg):
        result = router(cfg)
        block = result["elastic_buckling"]
        block["first_critical_load"] = cast(616860)
        return result

    monkeypatch.setattr(elastic_buckling_workflow, "router", typed)
    row = module.calculate()["fixed_free"][-1]
    assert type(row["first_critical_load"]) is float
    assert row["first_critical_load"] == 616860.0
    # |616860 - 616850.2751| / 616850.2751 = 9.7249 / 616850.2751 = 1.5765414060e-05
    assert row["euler_relative_error"] == 1.576541406e-05


def test_one_pin_has_zero_rigid_rotation_energy(tmp_path):
    from digitalmodel.structural.fe import elastic_buckling_workflow

    loads = [{"node": 4, "direction": "x", "magnitude": -1.0}]
    block = builder()._block(4, loads, {"pinned_nodes": [0]}, tmp_path)
    block.update(axial_force=1.0, reference={"euler_tolerance": 0.01})
    with pytest.raises(ValueError, match="rigid"):
        elastic_buckling_workflow.router({"elastic_buckling": block})


def test_cantilever_euler_default(tmp_path):
    from digitalmodel.structural.fe import elastic_buckling_workflow

    loads = [{"node": 4, "direction": "x", "magnitude": -1.0}]
    block = builder()._block(4, loads, {"fixed_nodes": [0]}, tmp_path)
    block.update(axial_force=1.0)
    result = elastic_buckling_workflow.router({"elastic_buckling": block})["elastic_buckling"]
    assert result["euler_reference_load"] == pytest.approx(math.pi**2 * EI / (2 * 2)**2)


def test_undeclared_section_cannot_receive_rectangle_credit(tmp_path):
    from digitalmodel.structural.fe import von_mises_workflow

    loads = [{"node": 4, "direction": "y", "magnitude": -18000}]
    block = builder()._block(4, loads, {"fixed_nodes": [0]}, tmp_path)
    for item in block["elements"]:
        item.update(A=math.pi * 0.05**2, I=math.pi * 0.05**4 / 4)
        item.pop("section", None)
    # Mc/I = 366.69 MPa > 355 MPa for the 100 mm diameter solid circle.
    with pytest.raises(ValueError, match="section"):
        von_mises_workflow.router({"von_mises": block})


def test_near_repeated_modes_match_report():
    from digitalmodel.structural.fe.elastic_buckling_workflow import _validate_distinct_modes

    _validate_distinct_modes([2468664.756410295, 2468664.756410299])
    assert "Nearly equal modes can pass" in (REPORT / "index.html").read_text()


def test_fixed_free_upper_bound():
    page = (REPORT / "index.html").read_text()
    bound = float(page.split("fixed-free column within ")[1].split()[0])
    assert 100 * (616851.5459 / 616850.2751 - 1) <= bound <= 0.00021


GRADED = {"short at x = 0": [0, *np.linspace(0.01, 100, 100)],
          "short at x = 100": [*np.linspace(0, 99.99, 100), 100]}


@pytest.mark.parametrize("mesh", GRADED)
@pytest.mark.parametrize("clamp", [{"fixed_nodes": [0]}, {"fixed_nodes": [100]},
                                   {"fixed_dofs": [{"node": 0, "dofs": ["y", "theta"]}]}])
def test_graded_cantilever_retains_first_mode(tmp_path, clamp, mesh, monkeypatch):
    """CSUN AM 317, experiment 5, p. 3. Fixed-free effective length is 2L."""
    from digitalmodel.structural.fe import elastic_buckling_workflow

    solver = elastic_buckling_workflow.ElasticBucklingSolver()
    monkeypatch.setattr(elastic_buckling_workflow, "ElasticBucklingSolver", lambda: solver)
    clamp_node = (clamp.get("fixed_nodes") or [0])[0]
    loads = [{"node": 100 - clamp_node, "direction": "x", "magnitude": -1.0}]
    block = builder()._block(100, loads, clamp, tmp_path)
    for node, x in zip(block["nodes"], GRADED[mesh]):
        node["x"] = x
    for element in block["elements"]:
        element.update(I=0.001, A=0.04)
    block.update(axial_force=1, reference={"effective_length_factor": 2})
    result = elastic_buckling_workflow.router({"elastic_buckling": block})["elastic_buckling"]
    euler = math.pi**2 * 200e9 * 0.001 / (2 * 100)**2
    assert result["euler_reference_load"] == pytest.approx(euler)
    assert result["first_critical_load"] == pytest.approx(euler, rel=1e-4)

    # The mode returned to the caller is a nodal displacement, v ~ 1 - cos(pi*x/2L).
    v = solver.get_mode_shape(0)[::2]
    x = np.array([node["x"] for node in block["nodes"]])
    distance = np.abs(x - x[clamp_node])
    np.testing.assert_allclose(v / v[100 - clamp_node], 1 - np.cos(np.pi * distance / 200),
                               atol=1e-4)

    # Releasing only the rotation leaves a mechanism at either end.
    block["boundary_conditions"] = {"pinned_nodes": [clamp_node]}
    with pytest.raises(ValueError, match="rigid"):
        elastic_buckling_workflow.router({"elastic_buckling": block})


# Imani, Mosqueda and Bruneau, MCEER-14-0008, Eq. (7.87) with L1 = 0.
# For a fixed-pinned column, tan(kL) = kL. Bisection on (π, 3π/2)
# gives the first positive root kL = 4.493409457909064.
TWO_PIN_FACTORS = {"pinned-pinned": math.pi**2, "fixed-pinned": 4.493409457909064**2,
                   "fixed-fixed": 4 * math.pi**2}


@pytest.mark.parametrize("h", [1e-3, 1e-4, np.float32(1e-6)])
@pytest.mark.parametrize("case,supports", [
    ("pinned-pinned", {"pinned_nodes": [0, 100]}),
    ("pinned-pinned", {"pinned_nodes": [np.int32(100), np.int32(0)]}),
    ("fixed-pinned", {"fixed_nodes": [0], "pinned_nodes": [100]}),
    ("fixed-fixed", {"fixed_nodes": [0, 100]}),
])
def test_short_element_at_second_pin(tmp_path, h, case, supports):
    """A 1 mm to 1 um element next to the last restraint keeps the Euler load."""
    from digitalmodel.structural.fe import elastic_buckling_workflow

    loads = [{"node": 100, "direction": "x", "magnitude": -1.0}]
    block = builder()._block(100, loads, supports, tmp_path)
    for node, x in zip(block["nodes"], [*np.linspace(0, 100 - float(h), 100), 100]):
        node["x"] = x
    for element in block["elements"]:
        element.update(I=0.001, A=0.04)
    block.update(axial_force=1, reference={"effective_length_factor": 1, "euler_tolerance": 5})
    result = elastic_buckling_workflow.router({"elastic_buckling": block})["elastic_buckling"]
    reference = TWO_PIN_FACTORS[case] * 200e9 * 0.001 / 100**2
    assert result["first_critical_load"] == pytest.approx(reference, rel=1e-6)


def test_eigenproblem_symmetry_is_relative_to_scale():
    """Round-off far below the largest entry is not asymmetry; a real skew is."""
    from digitalmodel.infrastructure.base_solvers.structural.buckling.elastic_buckling import (
        ElasticBucklingSolver,
    )

    solve = ElasticBucklingSolver()._solve_eigenvalue_problem
    K = np.array([[2.4e15, 1e-3], [0.0, 2.4e9]])
    assert solve(K, np.eye(2))[0].tolist() == pytest.approx([2.4e9, 2.4e15])
    with pytest.raises(ValueError, match="symmetric"):
        solve(np.array([[2.4e15, 1e5], [0.0, 2.4e9]]), np.eye(2))
    with pytest.raises(ValueError, match="geometric stiffness must be symmetric"):
        solve(np.eye(2), np.array([[1.0, 0.5], [0.0, 1.0]]))


def test_stiffness_factor_inputs():
    """A factor M with M.T @ M = K replaces K; bad or rank-deficient factors are refused."""
    from digitalmodel.infrastructure.base_solvers.structural.buckling.elastic_buckling import (
        ElasticBucklingSolver,
    )

    solve = ElasticBucklingSolver()._solve_eigenvalue_problem
    K = np.array([[4.0, 2.0], [2.0, 5.0]])
    factor = np.array([[2, 1], [0, 2]], dtype=np.int32)
    expected = solve(K, np.eye(2))[0]
    np.testing.assert_allclose(solve(K, np.eye(2), factor=factor)[0], expected, rtol=1e-14)
    for bad in ([[2, np.nan], [0, 2]], [[2, True], [0, 2]], np.ones((2, 3)),
                np.array([[2, 1], [0, 2]], dtype="timedelta64[s]")):
        with pytest.raises((TypeError, ValueError)):
            solve(K, np.eye(2), factor=bad)
    with pytest.raises(ValueError, match="Singular"):
        solve(K, np.eye(2), factor=[[2.0, 0.0], [1.0, 0.0]])
    with pytest.raises(ValueError, match="No finite positive"):
        solve(K, -np.eye(2), factor=factor)


def test_equivalent_end_clamps(tmp_path):
    from digitalmodel.structural.fe import elastic_buckling_workflow

    for end in (np.int32(0), np.int32(4)):
        loads = [{"node": 4 - end, "direction": "x", "magnitude": -1.0}]
        for supports in (
            {"fixed_nodes": [end]},
            {"fixed_dofs": [{"node": end, "dofs": ["y", "theta"]}]},
            {"pinned_nodes": [end], "fixed_dofs": [{"node": end, "dofs": ["RZ"]}]},
        ):
            block = builder()._block(4, loads, supports, tmp_path)
            block.update(axial_force=np.int32(1), reference={"euler_tolerance": 0.01})
            result = elastic_buckling_workflow.router({"elastic_buckling": block})["elastic_buckling"]
            assert result["euler_reference_load"] == pytest.approx(math.pi**2 * EI / (2 * 2)**2)
            assert result["euler_relative_error"] < 0.01


def test_buckling_matrices_require_finite_real_entries():
    from digitalmodel.infrastructure.base_solvers.structural.buckling.elastic_buckling import (
        ElasticBucklingSolver,
    )

    solve = ElasticBucklingSolver()._solve_eigenvalue_problem
    eye = np.eye(2, dtype=np.int32)
    for bad in (np.ma.array(eye, mask=[[0, 1], [0, 0]]), eye.astype(bool),
                eye.astype(complex), eye.astype("timedelta64[s]"), eye.astype("datetime64[D]"),
                [[1, np.nan], [0, 1]], [[1, None], [0, 1]], [[1, "bad"], [0, 1]],
                np.ones((2, 1)), np.empty((0, 0))):
        for pair in ((bad, eye), (eye, bad)):
            with pytest.raises((TypeError, ValueError)):
                solve(*pair)
    for unstable in ([[1, 1], [1, 1]], [[1, 2], [2, 1]], [[1, 2], [0, 1]]):
        with pytest.raises(ValueError, match="elastic stiffness"):
            solve(unstable, eye)
    assert solve(eye, eye)[0].tolist() == [1.0, 1.0]


def test_buckling_inputs_reject_lossy_conversions(tmp_path):
    from digitalmodel.structural.fe import elastic_buckling_workflow

    loads = [{"node": 4, "direction": "x", "magnitude": -1}]
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "ns"),
                np.datetime64("2026-01-01"), 1j, "bad"):
        for field in ("length", "effective_length_factor", "euler_tolerance",
                      "axial_force", "num_modes", "fixed_nodes", "fixed_dofs"):
            block = builder()._block(4, loads, {"fixed_nodes": [0]}, tmp_path)
            block.update(axial_force=1)
            if field in ("axial_force", "num_modes"):
                block[field] = bad
            elif field == "fixed_nodes":
                block["boundary_conditions"] = {field: [bad]}
            elif field == "fixed_dofs":
                block["boundary_conditions"] = {field: [{"node": bad, "dofs": ["y", "theta"]}]}
            else:
                block["reference"] = {field: bad}
            with pytest.raises((TypeError, ValueError)):
                elastic_buckling_workflow.router({"elastic_buckling": block})


def test_beam_inputs_validated_before_assembly(tmp_path):
    from digitalmodel.structural.fe import elastic_buckling_workflow

    block = builder()._block(4, [{"node": 4, "direction": "x", "magnitude": -1}],
                             {"fixed_nodes": [0]}, tmp_path)
    block.update(axial_force=1)
    for element in block["elements"]:
        del element["I"]
    with pytest.raises(ValueError, match="I"):
        elastic_buckling_workflow.router({"elastic_buckling": block})

    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "ns"),
                np.datetime64("2026-01-01"), 1j, "bad"):
        for group, fields in (("nodes", ("id", "x", "y")), ("elements", ("id", "node1", "node2", "E", "I", "A")),
                              ("loads", ("node", "magnitude")), ("material", ("E", "nu", "rho", "sigma_y"))):
            for field in fields:
                loads = [{"node": 4, "direction": "x", "magnitude": -1}]
                block = builder()._block(4, loads, {"fixed_nodes": [0]}, tmp_path)
                block.update(axial_force=1)
                record = block[group] if group == "material" else block[group][0]
                record[field] = bad
                with pytest.raises((ValueError, TypeError)):
                    elastic_buckling_workflow.router({"elastic_buckling": block})
