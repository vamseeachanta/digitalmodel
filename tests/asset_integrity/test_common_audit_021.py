"""Synthetic hand checks for the asset integrity calculation boundaries."""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.common.math_solvers import (
    Geometry, Polynomial, Scipy_Interpolation,
)
from digitalmodel.asset_integrity.common.parallel_process_components import ParallelProcessComponents
from digitalmodel.asset_integrity.common.run_status import solution_basis_record
from digitalmodel.asset_integrity.common.yml_utilities import ymlInput
from digitalmodel.asset_integrity.common.pipe_components import PipeComponents
from digitalmodel.asset_integrity.common.update_deep import AttributeDict


@pytest.mark.parametrize("coefficients", [
    [], [0, 0], [1, None, 0], [np.inf, -6], [0, np.nan], [True, -6], ["3", -6],
])
def test_invalid_polynomial_has_no_defined_finite_root_list(coefficients):
    with pytest.raises(ValueError, match="coefficients"):
        Polynomial().solve_by_coefficients(coefficients)


@pytest.mark.parametrize("x", [True, np.bool_(False), "3"])
def test_coordinate_is_a_measurement(x):
    with pytest.raises(ValueError, match="spatial_data_sets"):
        Geometry().max_distance_for_spatial_sets([[0, 0], [x, 4]])


@pytest.mark.parametrize("arg,name", [(0, "X"), (1, "y"), (3, "input_array_to_predict")])
def test_interpolation_rejects_boolean_measurements(arg, name):
    inputs = [[[0], [3]], [5., 11.], 1, [0]]
    inputs[arg] = {0: [[True], [3]], 1: [True, 11.], 3: [True]}[arg]
    with pytest.raises(ValueError, match=name):
        Scipy_Interpolation().solve_y_for_X(*inputs)


def test_numeric_solver_controls():
    # x(3x - 6) = 0, sqrt(3^2 + 4^2) = 5, two neighbours average (5 + 11)/2.
    assert sorted(Polynomial().solve_by_coefficients([0, 3, -6, 0])) == [0, 2]
    assert Polynomial().solve_by_coefficients([1, -1j])[0] == 1j
    assert Geometry().max_distance_for_spatial_sets([[0, 0], [3, 4]])["distance_min"] == 5
    y = Scipy_Interpolation().solve_y_for_X([[0], [3]], pd.Series([5., 11.]), 2, [0])
    assert y[0] == 8


@pytest.mark.parametrize("percent", [0, -1, 200, True, None, "50", np.nan])
def test_worker_fraction_outside_domain(monkeypatch, percent):
    pp = ParallelProcessComponents(None)
    monkeypatch.setattr(pp, "available_cpu_count", lambda: 2)
    with pytest.raises((ValueError, TypeError), match="percentage_utilization"):
        pp.get_number_of_workers(percent)


def test_flaw_growth_pool_size(monkeypatch):
    pp = ParallelProcessComponents(None)
    monkeypatch.setattr(pp, "available_cpu_count", lambda: 1)
    assert pp.get_number_of_workers(50) == pp.get_number_of_workers() == 1
    monkeypatch.setattr(pp, "available_cpu_count", lambda: 5)
    assert pp.get_number_of_workers(50) == 2  # floor(5 * 0.5)


@pytest.mark.parametrize("flag,qualified", [
    (None, False), (np.nan, False), ("True", False), (1, True), (False, False),
])
def test_only_explicit_false_excludes_unqualified_row(flag, qualified):
    table = pd.DataFrame({
        "assessed": [True, flag],
        "stress_intensity_solution_basis": ["table", "table"],
        "stress_intensity_solution_qualified": [True, qualified],
    })
    assert solution_basis_record({"t": table})["t"]["qualified"] is (flag is False)


@pytest.mark.parametrize("basis", [None, "", np.nan, "constant_values", "table"])
def test_qualification_requires_table_basis(basis):
    # BS7910_critical_flaw_limits._solution_basis qualifies only the table selection.
    table = pd.DataFrame({"stress_intensity_solution_basis": [basis],
                          "stress_intensity_solution_qualified": [True]})
    assert solution_basis_record({"t": table})["t"]["qualified"] is (basis == "table")


def test_overlay_only_changes_named_load(tmp_path):
    base = tmp_path / "base.yml"
    base.write_text("design: &load {pressure: 2000}\ntest: *load\n")
    update = tmp_path / "update.yml"
    update.write_text("test: {pressure: 1000}\n")
    assert ymlInput(base, update) == {"design": {"pressure": 2000}, "test": {"pressure": 1000}}


@pytest.mark.parametrize("where", ["base", "overlay", "stream"])
def test_duplicate_design_pressure_refused(tmp_path, where):
    base = tmp_path / "base.yml"
    update = tmp_path / "update.yml"
    duplicate = "design: {pressure: 2000, pressure: 1000}\n"
    base.write_text({"base": duplicate, "overlay": "x: 0", "stream": "x: 0\n---\n" + duplicate}[where])
    update.write_text(duplicate)
    with pytest.raises(ValueError, match="pressure"):
        ymlInput(base, update if where == "overlay" else None)


def test_duplicate_after_many_same_shaped_documents_refused(tmp_path):
    # load_all reuses one loader; freed node addresses of earlier documents
    # must not let a later duplicate skip the check.
    stream = tmp_path / "stream.yml"
    for n in range(1, 41):
        stream.write_text("design: {pressure: 2000, test: 1}\n---\n" * n
                          + "design: {pressure: 2000, pressure: 1000}\n")
        with pytest.raises(ValueError, match="pressure"):
            ymlInput(stream)


def test_merge_override_in_every_document_of_a_stream(tmp_path):
    stream = tmp_path / "stream.yml"
    doc = "design: &b {pressure: 2000}\ntest: {<<: *b, pressure: 1000}\n"
    stream.write_text("---\n".join([doc] * 30))
    assert ymlInput(stream) == {"design": {"pressure": 2000}, "test": {"pressure": 1000}}


def pipe_cfg(folder):
    pipe = "Outer_Pipe"
    code = "30 CFR Part 250"
    return AttributeDict({
        "default": {}, "Analysis": {"result_folder": str(folder) + "/", "file_name": "out"},
        pipe: {
            "Geometry": {"Nominal_OD": 12., "Nominal_ID": None, "Design_WT": .5,
                         "Corrosion_Allowance": .1},
            "Material": {"Material": "steel", "Material_Grade": "A",
                         "WeldFactor": {"Seamless": 1.}},
            "Manufacturing": {"Coupling Mass Ratio": 0.},
        },
        "Material": {"steel": {"E": 30e6, "Rho": .283, "Poissionsratio": .3,
                               "Grades": {"A": {"SMYS": 52000., "SMUS": 66000.}}}},
        "Inner_Pipe": None,
        "Design": [{
            "Load Condition": {pipe: "internal_pressure"},
            "InternalPressure": {pipe: 1000.}, "ExternalPressure": {pipe: 100.},
            "InternalFluid": {pipe: 0.}, "ExternalFluid": {pipe: 0.},
            "Temperature": {"Operating": {pipe: 100.}}, "Code": [{pipe: code}],
        }],
        "DesignFactors": {code: {"internal_pressure": {"Fd": .72}}},
    })


@pytest.mark.parametrize("field,bad", [
    ("Design_WT", True), ("Design_WT", 0), ("Design_WT", 7.), ("Design_WT", None),
    ("Nominal_OD", 0), ("Nominal_OD", -12.), ("Nominal_ID", np.nan),
    ("Nominal_ID", 12.), ("Nominal_ID", True),
    ("Corrosion_Allowance", -.1), ("Corrosion_Allowance", .5),
    ("Corrosion_Allowance", True), ("Corrosion_Allowance", None),
])
def test_pipe_geometry_before_capacity(tmp_path, field, bad):
    cfg = pipe_cfg(tmp_path)
    cfg["Outer_Pipe"]["Geometry"][field] = bad
    with pytest.raises((TypeError, ValueError), match=field):
        PipeComponents(cfg).evaluate_pipe_capacity()
    assert not (tmp_path / "out.yml").exists()


@pytest.mark.parametrize("field,bad", [
    ("SMYS", 0), ("SMYS", -52000.), ("SMYS", True), ("E", -30e6), ("Rho", -.283),
    ("InternalPressure", True), ("ExternalPressure", True),
    ("Fd", 1.5), ("Seamless", 1.5),
])
def test_pipe_material_and_pressure_inputs(tmp_path, field, bad):
    cfg = pipe_cfg(tmp_path)
    steel = cfg["Material"]["steel"]
    if field == "SMYS":
        steel["Grades"]["A"][field] = bad
    elif field == "Fd":
        cfg["DesignFactors"]["30 CFR Part 250"]["internal_pressure"][field] = bad
    elif field == "Seamless":
        cfg["Outer_Pipe"]["Material"]["WeldFactor"][field] = bad
    elif field.endswith("Pressure"):
        cfg["Design"][0][field]["Outer_Pipe"] = bad
    else:
        steel[field] = bad
    with pytest.raises((TypeError, ValueError), match=field):
        PipeComponents(cfg).evaluate_pipe_capacity()


@pytest.mark.parametrize("design,weld", [(1.5, 1.), (.72, 1.5), (.72, 1.)])
def test_b31_barlow_fractions(tmp_path, design, weld):
    cfg = pipe_cfg(tmp_path)
    code = "ASME B31.4-2016 Chapter IX Platform Piping"
    cfg["Design"][0]["Code"][0]["Outer_Pipe"] = code
    cfg["DesignFactors"][code] = {"internal_pressure": design, "D_over_T_Trasition_Ratio": 20}
    cfg["Outer_Pipe"]["Material"]["WeldFactor"]["Seamless"] = weld
    if design > 1 or weld > 1:
        with pytest.raises(ValueError, match="Fd|Seamless"):
            PipeComponents(cfg).evaluate_pipe_capacity()
    else:
        PipeComponents(cfg).evaluate_pipe_capacity()
        # D/t = 24 > 20, thin cylinder equilibrium as below.
        result = cfg["Result"]["Outer_Pipe"]["internal_pressure"][code]
        assert result["Design_WT_Max_Pressure"]["Zero Corrosion Allowance"] == 3220.


@pytest.mark.parametrize("derive", ["Nominal_OD", "Nominal_ID", "Design_WT"])
def test_pipe_pressure_and_section(tmp_path, derive):
    cfg = pipe_cfg(tmp_path)
    geometry = cfg["Outer_Pipe"]["Geometry"]
    geometry["Nominal_ID"] = 11.
    geometry[derive] = None
    PipeComponents(cfg).evaluate_pipe_capacity()
    # Thin cylinder equilibrium, psi. P = 100 + 2 * (52000 * .72) * t / 12.
    result = cfg["Result"]["Outer_Pipe"]["internal_pressure"]["30 CFR Part 250"]
    assert result["Design_WT_Max_Pressure"] == pytest.approx(
        {"Zero Corrosion Allowance": 3220., "With Corrosion Allowance": 2596.})
    area = math.pi * (12**2 - 11**2) / 4  # in²
    assert cfg["Design"][0]["mass"]["pipe"] == pytest.approx(area * .283 * 12)
    assert cfg["equivalent_pipe"]["section_properties"]["pipe"]["EA"] == pytest.approx(area * 30e6)


def test_nested_merge_override_is_valid(tmp_path):
    # yaml.org/type/merge.html: explicit keys override merged ones, also via a chain.
    base = tmp_path / "base.yml"
    base.write_text("design: &base {pressure: 2000}\n"
                    "test: &test {<<: *base, pressure: 1000}\n"
                    "repeat: {<<: *test}\n")
    cfg = ymlInput(base)
    assert [cfg[k]["pressure"] for k in ("design", "test", "repeat")] == [2000, 1000, 1000]


@pytest.mark.parametrize("merge,pressure", [("<<: *high, <<: *low", None),
                                            ("<<: [*high, *low]", 2000)])
def test_repeated_merge_key_refused(tmp_path, merge, pressure):
    base = tmp_path / "base.yml"
    base.write_text("high: &high {pressure: 2000}\nlow: &low {pressure: 1000}\n"
                    "design: {" + merge + "}\n")
    if pressure is None:
        with pytest.raises(ValueError, match="<<"):
            ymlInput(base)
    else:
        assert ymlInput(base)["design"]["pressure"] == pressure


def test_measured_wall_mawp_below_design_allowance(tmp_path):
    from digitalmodel.asset_integrity.common.API579_components import API579_components
    cfg = pipe_cfg(tmp_path)
    geometry = cfg["Outer_Pipe"]["Geometry"]
    geometry.update({"Nominal_ID": 11., "Corrosion_Allowance": .125})  # OD 12, wall .5
    # P = 100 + 2 * 52000 * .72 * t / 12 = 100 + 6240 t; t = 0.120 in gives 848.8 psi.
    assert API579_components(cfg).getMAWP(.120, cfg) == pytest.approx(848.8)
    assert geometry["Corrosion_Allowance"] == .125  # caller's design cfg untouched
    geometry["Corrosion_Allowance"] = .5  # nominal design validation still applies
    with pytest.raises(ValueError, match="Corrosion_Allowance"):
        PipeComponents(cfg).evaluate_pipe_capacity()


@pytest.mark.parametrize("wall", [np.nan, None, True, np.bool_(True), 0, -.1, 6.,
                                  np.timedelta64(1, "D"), 1j, "0.12", np.ma.masked])
def test_measured_wall_domain(tmp_path, wall):
    # Accepted: real, finite, 0 < t < OD / 2 = 6 in. Both diameters are given,
    # so a missing wall cannot fall back to (OD - ID) / 2 = 0.5 in (3220 psi).
    from digitalmodel.asset_integrity.common.API579_components import API579_components
    cfg = pipe_cfg(tmp_path)
    cfg["Outer_Pipe"]["Geometry"]["Nominal_ID"] = 11.
    with pytest.raises((TypeError, ValueError), match="Design_WT"):
        API579_components(cfg).getMAWP(wall, cfg)


def test_measured_wall_numpy_integer(tmp_path):
    from digitalmodel.asset_integrity.common.API579_components import API579_components
    cfg = pipe_cfg(tmp_path)
    # 100 + 6240 * 1 = 6340 psi.
    assert API579_components(cfg).getMAWP(np.int32(1), cfg) == pytest.approx(6340.)
