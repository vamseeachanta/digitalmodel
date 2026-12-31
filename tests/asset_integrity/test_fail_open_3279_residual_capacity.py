"""Residual fail-open variants of #3279 in pipe capacity, YAML and BS 7910.

A85 ``custom.PipeCapacity.VonMises_Pipe`` inversions, A87 the legacy
``common.ymlInput`` overlay loader, A77/A74/A72 durable records of the legacy
BS 7910 engine. The VonMises and BS 7910 methods run on stubs that bypass the
constructors and replace only the stress or FAD callbacks.
"""

from __future__ import annotations

import math
import sys
from types import ModuleType, SimpleNamespace
from unittest.mock import MagicMock

import pandas as pd
import pytest
import yaml

from digitalmodel.asset_integrity.common import ymlInput as legacy_yml
from digitalmodel.asset_integrity.common.BS7910_critical_flaw_limits import (
    with_not_assessed_rows,
)
from digitalmodel.asset_integrity.common.data import AttributeDict
from digitalmodel.asset_integrity.common.run_status import (
    flaw_limits_record,
    solution_basis_record,
)
from digitalmodel.asset_integrity.custom.PipeCapacity import VonMises_Pipe

from .test_fail_open_3279_bs7910 import (
    _LEGACY_CONCAT,
    _AnnexGrowthStub,
    _ApplicabilitySweepStub,
    _approximate,
    _detailed,
    _GrowthStub,
    _histograms,
)

PIPE = "Outer_Pipe"


# --- A85: VonMises_Pipe inversions -----------------------------------------

def _vm(stress_of, p_i=1000.0, ratio=0.5, smys=52000.0, t=0.5):
    """VonMises_Pipe with a stubbed stress; allowable = 0.5 x 52000 = 26000 psi."""
    vm = object.__new__(VonMises_Pipe)
    vm.cfg = {PIPE: {"Geometry": {"Design_WT": t}}}
    vm.pipe_flag = PIPE
    vm.D_o, vm.t, vm.P_i, vm.P_o = 12.0, t, p_i, 0.0
    vm.loads = {"allowable_stress_to_yield_ratio": ratio,
                "InternalPressure": {PIPE: p_i}, "ExternalPressure": {PIPE: 0.0}}
    vm.section_properties = {"SMYS": smys}
    vm.get_stress = lambda: stress_of(vm)
    return vm


@pytest.mark.parametrize("p_i", [
    pytest.param(1000.0, id="sweep-half-to-double"),
    pytest.param(100.0, id="sweep-0-to-25000"),
])
def test_a85_burst_pressure_allowable_below_every_sample_raises(p_i):
    # sigma = 30000 + P_i > 26000 at every trial; np.interp used to return
    # the first trial pressure (500.0 psi, 0.0 psi), which itself fails.
    vm = _vm(lambda v: 30000.0 + v.P_i, p_i=p_i)
    with pytest.raises(ValueError, match="outside the sampled stress range"):
        vm.get_burst_pressure(t=0.5)
    assert vm.P_i == p_i and vm.t == 0.5


def test_a85_burst_pressure_allowable_above_every_sample_raises():
    vm = _vm(lambda v: 1.0 + v.P_i)
    with pytest.raises(ValueError, match="outside the sampled stress range"):
        vm.get_burst_pressure(t=0.5)


def test_a85_burst_pressure_non_monotone_stress_raises():
    # Several crossings of 26000 psi; np.interp used to return 942.4 psi.
    vm = _vm(lambda v: 26000.0 + 5000.0 * math.sin(v.P_i / 150.0))
    with pytest.raises(ValueError, match="not monotone"):
        vm.get_burst_pressure(t=0.5)


def test_a85_burst_pressure_non_finite_stress_raises():
    vm = _vm(lambda v: float("nan"))
    with pytest.raises(ValueError, match="not finite"):
        vm.get_burst_pressure(t=0.5)


def test_a85_burst_pressure_bracketed_crossing_is_unchanged():
    # sigma = 25000 + P_i reaches 26000 psi at P_i = 1000 psi.
    vm = _vm(lambda v: 25000.0 + v.P_i)
    assert vm.get_burst_pressure(t=0.5) == pytest.approx(1000.0)
    assert vm.P_i == 1000.0


def test_a85_burst_minimum_thickness_non_finite_stress_raises():
    # NaN failed every comparison and fell through to the 0.969 in ceiling.
    vm = _vm(lambda v: float("nan"))
    with pytest.raises(ValueError, match="not finite"):
        vm.get_burst_minimum_thickness()
    assert vm.t == 0.5 and vm.P_i == 1000.0


# --- A87: legacy common.ymlInput overlay -----------------------------------

def _base(tmp_path):
    base = tmp_path / "base.yml"
    base.write_text(yaml.safe_dump({"pressure": 1000}))
    return str(base)


@pytest.mark.parametrize("text", [
    pytest.param(None, id="missing"),
    pytest.param(":\n  - bad-yaml", id="malformed"),
    pytest.param("", id="empty"),
    pytest.param("- 1\n- 2\n", id="list"),
])
def test_a87_legacy_loader_requested_overlay_failure_raises(tmp_path, text):
    overlay = tmp_path / "overlay.yml"
    if text is not None:
        overlay.write_text(text)
    with pytest.raises(ValueError, match="Requested update overlay"):
        legacy_yml.ymlInput(_base(tmp_path), str(overlay))


def test_a87_legacy_loader_absent_and_valid_overlay_still_load(tmp_path):
    base = _base(tmp_path)
    assert legacy_yml.ymlInput(base, None) == {"pressure": 1000}
    overlay = tmp_path / "overlay.yml"
    overlay.write_text(yaml.safe_dump({"pressure": 2000}))
    assert legacy_yml.ymlInput(base, str(overlay)) == {"pressure": 2000}


# --- A77: end service life and confirmed zero demand -----------------------

@pytest.mark.parametrize("end_life", [0, -1, float("nan")])
def test_a77_detailed_growth_rejects_nonpositive_end_life(end_life):
    # values = [0] gave life_nsteps = 0 and one zero-growth row.
    stub = _GrowthStub()
    stub.cfg.default["settings"]["service_life"]["values"] = [end_life]
    with pytest.raises(ValueError, match="service life"):
        _detailed(stub, [0, 0, 4])


@pytest.mark.parametrize("solver", [_approximate, _detailed],
                         ids=["approximate", "detailed"])
def test_a77_all_zero_histogram_is_recorded_as_confirmed_zero(solver):
    table = solver(_GrowthStub(), [0, 0, 0])
    assert set(table.demand_basis) == {"CONFIRMED_ZERO"}


@pytest.mark.parametrize("solver", [_approximate, _detailed],
                         ids=["approximate", "detailed"])
def test_a77_nonzero_histogram_is_recorded_as_histogram_demand(solver):
    table = solver(_GrowthStub(), [0, 0, 4])
    assert set(table.demand_basis) == {"HISTOGRAM"}


# --- A74: durable stress-intensity basis -----------------------------------

def _table_growth():
    stub = _AnnexGrowthStub("table", "internal_surface", "axial")
    histograms = _histograms([0, 0, 4])
    stub.get_approximate_flaw_growth_due_to_histograms(histograms, 1.0)
    stub.get_flaw_growth_due_to_histograms(histograms, 1.0)
    return stub


@_LEGACY_CONCAT
def test_a74_approximate_table_carries_unqualified_basis_after_table_step():
    # The detailed step sets the instance marker to qualified; the
    # approximate table was computed with fixed coefficients and keeps that.
    stub = _table_growth()
    assert stub.stress_intensity_solution_qualified is True
    approx = stub.approximate_flaw_growth_df
    assert set(approx.stress_intensity_solution_basis) == {"constant_values"}
    assert set(approx.stress_intensity_solution_qualified) == {False}
    growth = stub.flaw_growth_df
    assert set(growth.stress_intensity_solution_basis) == {"table"}
    assert set(growth.stress_intensity_solution_qualified) == {True}
    record = solution_basis_record({
        "approximate_min_initial_flaw": approx, "flaw_growth": growth})
    assert record == {
        "approximate_min_initial_flaw": {"bases": ["constant_values"],
                                         "qualified": False},
        "flaw_growth": {"bases": ["table"], "qualified": True},
    }


def test_a74_mixed_or_unrecorded_basis_is_not_reported_qualified():
    mixed = pd.DataFrame({
        "stress_intensity_solution_basis": ["table", "constant_values"],
        "stress_intensity_solution_qualified": [True, False]})
    unrecorded = pd.DataFrame({"a": [1.0]})
    empty = pd.DataFrame({"stress_intensity_solution_qualified": []})
    record = solution_basis_record(
        {"mixed": mixed, "unrecorded": unrecorded, "empty": empty})
    assert {name: entry["qualified"] for name, entry in record.items()} == {
        "mixed": False, "unrecorded": False, "empty": False}


def test_a74_unstable_limit_rows_carry_their_basis():
    # The sweep stub calls no annex selection: the basis is unrecorded and
    # therefore not qualified.
    stub = _ApplicabilitySweepStub([10.0])
    stub.iterate_flaw_length_for_unstable_limits()
    table = stub.critical_allowable_flaw_df
    assert table.stress_intensity_solution_basis.tolist() == [None]
    assert solution_basis_record({"t": table})["t"]["qualified"] is False


# --- A72: not-assessed flaw lengths in saved output and status -------------

def test_a72_not_assessed_length_is_a_saved_row_with_reason():
    stub = _ApplicabilitySweepStub([0.5, 10.0])
    stub.iterate_flaw_length_for_unstable_limits()
    saved = with_not_assessed_rows(
        stub.critical_allowable_flaw_df, stub.not_assessed_flaws,
        "fracture_limit", "flaw_length", location="internal_surface")
    assert saved.flaw_length.tolist() == [10.0, 0.5]
    assert saved.assessed.tolist() == [True, False]
    skipped = saved[~saved.assessed.astype(bool)].iloc[0]
    assert "a/c" in skipped.not_assessed_reason
    assert pd.isna(skipped.flaw_depth) and pd.isna(skipped.K_r)


@_LEGACY_CONCAT
def test_a72_save_result_tables_writes_not_assessed_rows(tmp_path):
    from digitalmodel.asset_integrity.common.fracture_mechanics_components import (
        FractureMechanicsComponents,
    )

    critical = _ApplicabilitySweepStub([0.5, 10.0])
    critical.iterate_flaw_length_for_unstable_limits()
    critical.result = {"internal_surface": {
        "fracture_limit": critical.critical_allowable_flaw_df}}
    growth = _AnnexGrowthStub("constant_values", "internal_surface", "axial",
                              c_array=(0.5, 10.0))
    histograms = _histograms([0, 0, 4])
    growth.get_approximate_flaw_growth_due_to_histograms(histograms, 1.0)
    growth.get_flaw_growth_due_to_histograms(histograms, 1.0)

    # Supply the selected initial row as well as the full growth history.
    growth.initial_allowable_flaw_df = growth.flaw_growth_df.head(1)

    components = object.__new__(FractureMechanicsComponents)
    components.cfg = AttributeDict(
        Analysis={"result_folder": str(tmp_path) + "/", "file_name": "run"},
        default={"settings": {"location_array": ["internal_surface"]}})
    components.fad = {"option_1": pd.DataFrame({"L_r": [0.0], "K_r": [1.0]})}
    components.bs7910_2013_critical_flaw = critical
    components.bs7910_2013_flaw_growth = growth
    components.save_result_tables()

    # The detailed growth of c = 0.5 has no approximate seed depth (A78).
    for suffix, length_column, reason in (
            ("unstable_fracture_limits", "flaw_length", "a/c"),
            ("approximate_min_initial_flaw", "initial_flaw_length", "a/c"),
            ("flaw_growth", "c", "initial flaw depth"),
            ("time_marching_min_initial_flaw", "c", "initial flaw depth")):
        saved = pd.read_csv(tmp_path / f"run_{suffix}.csv")
        skipped = saved[saved.assessed == False]  # noqa: E712
        assert skipped[length_column].tolist() == [0.5], suffix
        assert reason in skipped.not_assessed_reason.iloc[0], suffix
        assert set(saved[saved.assessed == True][length_column]) == {10.0}  # noqa: E712
    approx = pd.read_csv(tmp_path / "run_approximate_min_initial_flaw.csv")
    assessed = approx[approx.assessed == True]  # noqa: E712
    assert set(assessed.stress_intensity_solution_basis) == {"constant_values"}
    assert set(assessed.demand_basis) == {"HISTOGRAM"}


def test_a72_flaw_limits_record_is_not_plain_evaluated_with_skipped_flaw():
    entry = {"stage": "fracture_limit", "flaw_location": "internal_surface",
             "flaw_orientation": "axial", "flaw_length": 0.5,
             "assessed": False, "reason": "a/c=2.0 above 1.0"}
    record = flaw_limits_record("flag", [entry], "0" * 64)
    assert record["status"] == "PARTIALLY_EVALUATED"
    assert record["not_assessed"] == [entry]
    assert flaw_limits_record("flag", [], "0" * 64)["status"] == "EVALUATED"


def test_a72_fracture_mechanics_status_reports_not_assessed_flaw(monkeypatch):
    from digitalmodel.asset_integrity.fracture_mechanics import (
        fracture_mechanics,
    )

    name = "digitalmodel.asset_integrity.common.fracture_mechanics_components"
    module = ModuleType(name)
    factory = MagicMock()
    module.FractureMechanicsComponents = factory
    monkeypatch.setitem(sys.modules, name, module)
    entry = {"stage": "flaw_growth", "flaw_location": "internal_surface",
             "flaw_orientation": "axial", "flaw_length": 0.5,
             "assessed": False, "reason": "a/c above limit"}
    factory.return_value.bs7910_2013_critical_flaw = SimpleNamespace(
        not_assessed_flaws=[], result={})
    factory.return_value.bs7910_2013_flaw_growth = SimpleNamespace(
        not_assessed_flaws=[entry],
        approximate_flaw_growth_df=pd.DataFrame({
            "stress_intensity_solution_basis": ["constant_values"],
            "stress_intensity_solution_qualified": [False]}),
        flaw_growth_df=pd.DataFrame({
            "stress_intensity_solution_basis": ["table"],
            "stress_intensity_solution_qualified": [True]}))
    cfg = {"default": {"Analysis": {"fracture_mechanics": {"flaw_limits": True}}}}

    fracture_mechanics(cfg)

    status = cfg["Result"]["fracture_mechanics_check_status"]
    assert status["flaw_limits"]["status"] == "PARTIALLY_EVALUATED"
    assert status["flaw_limits"]["not_assessed"] == [entry]
    assert status["stress_intensity_solution"] == {
        "approximate_min_initial_flaw": {"bases": ["constant_values"],
                                         "qualified": False},
        "flaw_growth": {"bases": ["table"], "qualified": True},
    }
