"""Fail-closed guards for the legacy BS 7910 engine and YAML overlay (#3279).

Findings A72-A77 (``asset_integrity.common.BS7910_critical_flaw_limits``) and
A87 (``asset_integrity.common.yml_utilities``). The class constructor needs
external solution tables, so the methods run on stubs that bypass it and
replace only the callbacks a test does not exercise.
"""

from __future__ import annotations

import math
from types import SimpleNamespace

import pandas as pd
import pytest
import yaml

from digitalmodel.asset_integrity.common import yml_utilities as yu
from digitalmodel.asset_integrity.common.BS7910_critical_flaw_limits import (
    BS7910_2013,
)
from digitalmodel.asset_integrity.common.data import AttributeDict

FAD_COLUMNS = [
    "geometry", "flaw_orientation", "flaw_location", "theta", "flaw_depth",
    "flaw_length", "K_r", "L_r", "K_r_allowable",
]
APPROX_COLUMNS = [
    "component", "service_life", "geometry", "flaw_orientation", "flaw_location",
    "theta", "initial_flaw_depth", "initial_flaw_length", "a", "c", "K_r",
    "L_r", "K_r_allowable",
]
GROWTH_COLUMNS = [
    "component", "service_life", "geometry", "flaw_orientation", "flaw_location",
    "theta", "a", "c", "K_r", "L_r", "K_r_allowable",
]


# --- A72: flaw applicability checks ---------------------------------------

def _geometry_stub(a, c, B=10.0, ri=50.0, W=1000.0, annex="Annex_M_7_2_2",
                   location="internal_surface", B_dash=None):
    return SimpleNamespace(stress_intensity_annex=annex, a=a, c=c, B=B, ri=ri,
                           W=W, B_dash=B_dash,
                           flaw=SimpleNamespace(location=location))


def test_a72_finding_probe_out_of_range_flaw_raises():
    # a/B = 0.9 > 0.8 and 2c/W = 1.0 > 0.15; the method used to return None.
    stub = _geometry_stub(a=9.0, c=10.0, B=10.0, ri=100.0, W=20.0)
    with pytest.raises(ValueError, match="beyond code limits"):
        BS7910_2013.perform_flaw_dimension_acceptance_check(stub)


@pytest.mark.parametrize("kwargs, ratio", [
    pytest.param(dict(a=9.0, c=10.0), "a/B", id="a-over-B"),
    pytest.param(dict(a=6.0, c=4.0), "a/c", id="a-over-c"),
    pytest.param(dict(a=2.0, c=4.0, ri=20.0), "B/ri", id="B-over-ri"),
    pytest.param(dict(a=2.0, c=4.0, W=40.0), "2c/W", id="2c-over-W"),
    pytest.param(dict(a=float("nan"), c=4.0), "a/B", id="nan-depth"),
])
def test_a72_each_applicability_check_raises(kwargs, ratio):
    with pytest.raises(ValueError, match=ratio):
        BS7910_2013.perform_flaw_dimension_acceptance_check(_geometry_stub(**kwargs))


def test_a72_embedded_flaw_check_raises():
    # Annex M.4.3 limit a/B' <= 0.625 * a/c + 0.6: a/c = 0.05 gives 0.63,
    # exceeded by a/B' = 0.9.
    stub = _geometry_stub(a=0.9, c=18.0, annex="Annex_M_4_3",
                          location="embedded", B_dash=1.0, W=1000.0)
    with pytest.raises(ValueError, match="B_dash"):
        BS7910_2013.perform_flaw_dimension_acceptance_check(stub)


def test_a72_in_range_flaw_still_passes():
    BS7910_2013.perform_flaw_dimension_acceptance_check(_geometry_stub(2.0, 4.0))


# --- A73: finite-width correction domain ----------------------------------

@pytest.mark.parametrize("annex, extra", [
    pytest.param("Annex_M_4_1", dict(B=10.0), id="surface"),
    pytest.param("Annex_M_4_3", dict(B_dash=10.0), id="embedded"),
])
def test_a73_finite_width_domain_error_raises(annex, extra):
    # sec argument sqrt(pi * 10 * sqrt(0.2)) = 3.75 rad: cos < 0, so the
    # secant has no square root; fw used to fall back to 1.
    stub = SimpleNamespace(stress_intensity_annex=annex, a=1.0, c=10.0, W=1.0,
                           **extra)
    with pytest.raises(ValueError, match="finite-width"):
        BS7910_2013.get_finite_width_correction_factor(stub)


def test_a73_unknown_annex_raises():
    stub = SimpleNamespace(stress_intensity_annex="Annex_X", a=1.0, c=1.0,
                           W=100.0, B=10.0)
    with pytest.raises(ValueError, match="finite-width"):
        BS7910_2013.get_finite_width_correction_factor(stub)


def test_a73_valid_geometry_keeps_secant_value():
    stub = SimpleNamespace(stress_intensity_annex="Annex_M_4_1", a=2.0, c=10.0,
                           W=1000.0, B=10.0)
    BS7910_2013.get_finite_width_correction_factor(stub)
    arg = math.sqrt(math.pi * 10.0 / 1000.0 * math.sqrt(2 * 2.0 / 10.0))
    assert stub.fw == pytest.approx(math.sqrt(1 / math.cos(arg)), rel=1e-12)


# --- A74: stress-intensity solution selection ------------------------------

class _SolutionStub(BS7910_2013):
    def __init__(self, settings, location="internal_surface"):
        self.cfg = AttributeDict(
            default={"settings": {"scf_bending": 1.0, **settings}},
            pipe_properties={"geometry": {"Nominal_ID": 10.0, "Nominal_OD": 12.0}},
            Outer_Pipe={"Geometry": {"Design_WT": 1.0}},
        )
        # B = 25.4 mm, ri = 127 mm: B/ri = 0.2; a/B = 0.197, a/c = 0.5.
        self.flaw = AttributeDict(location=location, theta=90,
                                  dimensions={"a": 5.0, "c": 10.0})
        self.a, self.c = 5.0, 10.0


@pytest.mark.parametrize("annex, location", [
    pytest.param("Annex_M_7_2_2", "internal_surface", id="internal-axial"),
    pytest.param("Annex_M_7_2_4", "external_surface", id="external-axial"),
    pytest.param("Annex_M_7_3_2", "internal_surface", id="internal-circ"),
])
def test_a74_missing_solution_selection_raises(annex, location):
    stub = _SolutionStub({}, location)
    stub.stress_intensity_annex = annex
    with pytest.raises(ValueError, match="stress_intensity_factor_solution"):
        getattr(stub, "get_stress_intensity_factor_solution_" + annex)()


@pytest.mark.parametrize("annex, location", [
    pytest.param("Annex_M_7_2_4", "external_surface", id="external-axial"),
    pytest.param("Annex_M_7_3_2", "internal_surface", id="internal-circ"),
])
def test_a74_table_request_without_table_data_raises(annex, location):
    stub = _SolutionStub({"stress_intensity_factor_solution": "table"}, location)
    stub.stress_intensity_annex = annex
    with pytest.raises(ValueError, match="no table"):
        getattr(stub, "get_stress_intensity_factor_solution_" + annex)()


def test_a74_explicit_constant_values_are_marked_nonqualifying():
    stub = _SolutionStub({"stress_intensity_factor_solution": "constant_values"})
    stub.stress_intensity_annex = "Annex_M_7_2_2"
    stub.get_stress_intensity_factor_solution_Annex_M_7_2_2()
    assert stub.stress_intensity["deep"]["M_m"] == 0.932
    assert stub.stress_intensity_solution_basis == "constant_values"
    assert stub.stress_intensity_solution_qualified is False


# --- A75: governing crack-front point --------------------------------------

class _FadStub(BS7910_2013):
    """Table-driven internal axial flaw; bending and secondary stress zero."""

    def __init__(self, deep_M_m, free_surface_M_m):
        self.cfg = AttributeDict(
            default={"settings": {"ctod": 0.2, "scf_bending": 1.0}},
            loading={
                "primary_membrane_stress": {"value": 10000.0,
                                            "membrane_factor": 1.0,
                                            "bending_factor": 0.0},
                "secondary_membrane_stress": {"stress_to_yield": {"axial": 0.0},
                                              "bending_factor": 0.0},
            },
        )
        self.flaw = AttributeDict(geometry="thin_pipe", orientation="axial",
                                  location="internal_surface", theta=90,
                                  dimensions={"a": 2.0, "c": 10.0})
        self.material_grade_properties = {"SMYS": 450.0, "SMUS": 535.0}
        self.material_properties = {"E": 207000.0, "Poissionsratio": 0.3}
        self.delta_P_m = self.delta_P_b = 0.0
        self._points = {"deep": deep_M_m, "free_surface": free_surface_M_m}

    def get_stress_intensity_factor_solution_by_annex(self, reference_section):
        self.M, self.fw = 1, 1
        self.stress_intensity = {
            key: {"M_m": m, "M_b": 1.0, "M_km": 1.0, "M_kb": 1.0}
            for key, m in self._points.items()
        }

    def get_reference_stress_by_annex(self, reference_section):
        self.reference_stress = 225.0


def test_a75_free_surface_point_governs_when_larger():
    baseline = _FadStub(1.0, 1.0)
    baseline.get_flaw_fad_properties()
    stub = _FadStub(1.0, 2.0)
    stub.get_flaw_fad_properties()
    # K_r is linear in M_m here (no bending, no plasticity correction).
    assert stub.K_r == pytest.approx(2 * baseline.K_r, rel=1e-12)
    assert stub.governing_crack_front_point == "free_surface"


def test_a75_deep_point_governs_when_larger():
    stub = _FadStub(2.0, 1.0)
    stub.get_flaw_fad_properties()
    reference = _FadStub(2.0, 2.0)
    reference.get_flaw_fad_properties()
    assert stub.K_r == pytest.approx(reference.K_r, rel=1e-12)
    assert stub.governing_crack_front_point == "deep"


def test_a75_unevaluable_crack_front_point_raises():
    with pytest.raises(ValueError, match="free_surface"):
        _FadStub(1.0, float("nan")).get_flaw_fad_properties()


# --- A76: critical-allowable row selection ---------------------------------

class _SweepStub(BS7910_2013):
    def __init__(self, k_r_of_depth):
        self.cfg = AttributeDict(default={"settings": {
            "theta_array": [90], "fad_properties_columns": FAD_COLUMNS,
            "save_detailed_results": False}})
        self.flaw = AttributeDict(geometry="thin_pipe", orientation="axial",
                                  location="internal_surface", dimensions={})
        self.critical_allowable_flaw_df = pd.DataFrame(columns=FAD_COLUMNS)
        self._k_r_of_depth = k_r_of_depth

    def get_flaw_fad_properties(self):
        self.K_r = self._k_r_of_depth(self.flaw.dimensions["a"])
        self.L_r = 0.1

    def get_K_r_allowable(self):
        self.K_r_allowable = 1.0


def _sweep(k_r_of_depth, nsteps=3):
    stub = _SweepStub(k_r_of_depth)
    stub.iterate_flaw_length_for_unstable_limits_for_single_c_value(
        nsteps, 1.0, 1.0, 10.0)
    return stub.critical_allowable_flaw_df


def test_a76_initial_failing_depth_is_not_saved_as_allowable():
    # Every depth fails; iloc[0 - 1] used to save depth 3 as allowable.
    with pytest.raises(ValueError, match="no allowable flaw"):
        _sweep(lambda a: 2.0)


def test_a76_nan_k_r_is_not_saved_as_allowable():
    with pytest.raises(ValueError, match="non-finite"):
        _sweep(lambda a: float("nan"))


def test_a76_last_passing_depth_is_selected():
    # K_r = a / 2: depths 1 and 2 pass (K_r <= 1), depth 3 fails.
    table = _sweep(lambda a: a / 2)
    assert table.flaw_depth.tolist() == [2.0]


class _GrowthStub(BS7910_2013):
    """Histogram solvers with a stubbed FAD; Paris law runs unchanged."""

    def __init__(self, histogram_cfg=None, k_r=0.0, f_o_s_cfg=1.0):
        self.cfg = AttributeDict(
            loading={"histograms": {"from_xlsx": [
                {"bins_upper_edge": 3000, **(histogram_cfg or {})}]}},
            paris_curve={"transfer_delta_K": 1e9, "A_1": 1e-8, "m_1": 3,
                         "A_2": 0.0, "m_2": 0.0},
            default={"settings": {
                "a_array": {"start": 1.0, "end": 2.0, "step": 1.0},
                "c_array": [10.0],
                "approximate_initial_flaw_properties_columns": APPROX_COLUMNS,
                "flaw_growth_properties_columns": GROWTH_COLUMNS,
                "service_life": {"values": [1], "solution_step": 1},
                "save_detailed_results": False,
                "factor_of_safety": f_o_s_cfg,
            }},
        )
        self.flaw = AttributeDict(dimensions={}, geometry="surface", theta=90)
        self._k_r = k_r
        # The approximate result seeds the detailed growth at 0.75 x its
        # initial depth (A78): 16/15 mm gives the 0.8 mm seed.
        self.approximate_flaw_growth_df = pd.DataFrame(
            [["component", "external", "circumferential", 10.0, 16 / 15]],
            columns=["component", "flaw_location", "flaw_orientation",
                     "initial_flaw_length", "initial_flaw_depth"])

    def get_flaw_fad_properties(self):
        self.delta_K_I = 10 * getattr(self, "delta_P_b", 0.0)
        self.K_r, self.L_r = self._k_r, 0.0

    def get_K_r_allowable(self):
        self.K_r_allowable = 1.0


def _histograms(counts):
    return pd.DataFrame({"bins": [0, 1000, 2000], "component": counts})


def _approximate(stub, counts, service_life=1, f_o_s=1.0):
    return stub.get_approximate_flaw_growth_solution_for_single_flaw_location(
        1.0, 1, f_o_s, _histograms(counts), "external", service_life,
        "circumferential")


def _detailed(stub, counts, f_o_s=1.0):
    return stub.get_flaw_growth_for_single_flaw_location(
        1.0, 1, f_o_s, _histograms(counts), "external", "circumferential")


def test_a76_approximate_selector_rejects_initial_failure():
    with pytest.raises(ValueError, match="no allowable flaw"):
        _approximate(_GrowthStub(k_r=2.0), [0, 0, 4])


def test_a76_approximate_selector_rejects_nan_k_r():
    with pytest.raises(ValueError, match="non-finite"):
        _approximate(_GrowthStub(k_r=float("nan")), [0, 0, 4])


def test_a76_growth_loop_rejects_nan_fad_comparison():
    # NaN >= 1.0 is False, so a NaN K_r used to be saved as a grown flaw.
    with pytest.raises(ValueError, match="non-finite"):
        _detailed(_GrowthStub(k_r=float("nan")), [0, 0, 4])


# --- A77: histogram cycle counts and demand factors ------------------------

@pytest.mark.parametrize("counts", [
    pytest.param([float("nan"), 0, 4], id="nan"),
    pytest.param([-2, 0, 4], id="negative"),
    pytest.param([float("inf"), 0, 4], id="inf"),
    pytest.param([None, 0, 4], id="missing"),
])
@pytest.mark.parametrize("solver", [_approximate, _detailed],
                         ids=["approximate", "detailed"])
def test_a77_invalid_cycle_counts_raise(solver, counts):
    with pytest.raises(ValueError, match="cycle counts"):
        solver(_GrowthStub(), counts)


@pytest.mark.parametrize("f_o_s", [0.0, -1.0, float("nan")])
@pytest.mark.parametrize("solver", [_approximate, _detailed],
                         ids=["approximate", "detailed"])
def test_a77_nonpositive_factor_of_safety_raises(solver, f_o_s):
    with pytest.raises(ValueError, match="factor of safety"):
        solver(_GrowthStub(), [0, 0, 4], f_o_s=f_o_s)


@pytest.mark.parametrize("service_life", [0, -1, float("nan")])
def test_a77_nonpositive_service_life_raises(service_life):
    with pytest.raises(ValueError, match="service life"):
        _approximate(_GrowthStub(), [0, 0, 4], service_life=service_life)


def test_a77_nonpositive_solution_step_raises():
    stub = _GrowthStub()
    stub.cfg.default["settings"]["service_life"]["solution_step"] = 0
    with pytest.raises(ValueError, match="solution_step"):
        _detailed(stub, [0, 0, 4])


def test_a77_explicit_zero_counts_remain_zero_demand():
    table = _detailed(_GrowthStub(), [0, 0, 0])
    assert table.a.iloc[-1] == pytest.approx(0.8)


# --- A74 review: growth keeps the user's solution selection ---------------

# The legacy aggregators concatenate onto an empty DataFrame; pandas'
# FutureWarning about that is unrelated to these checks.
_LEGACY_CONCAT = pytest.mark.filterwarnings(
    "ignore:The behavior of DataFrame concatenation:FutureWarning")


class _AnnexGrowthStub(_GrowthStub):
    """Growth solvers that run the real annex selection and acceptance check.

    B = 25.4 mm, ri = 127 mm; only K_r and delta_K_I are stubbed.
    """

    def __init__(self, selection, location, orientation, c_array=(10.0,)):
        super().__init__()
        settings = self.cfg.default["settings"]
        settings.update(scf_bending=1.0, multi_process=False,
                        location_array=[location],
                        orientation_array=[orientation],
                        c_array=list(c_array))
        if selection is not None:
            settings["stress_intensity_factor_solution"] = selection
        self.cfg.loading["histograms"]["from_xlsx"][0]["component_index"] = [1]
        self.cfg.update(
            pipe_properties={"geometry": {"Nominal_ID": 10.0,
                                          "Nominal_OD": 12.0}},
            Outer_Pipe={"Geometry": {"Design_WT": 1.0}})
        self.flaw.geometry = "thin_pipe"
        self.table_lookups = 0

    def get_stress_intensity_solution_by_table_data(self, table):
        self.table_lookups += 1
        return {"deep": {"M_m": 1.0, "M_b": 1.0, "M_km": 1.0, "M_kb": 1.0}}

    def get_flaw_fad_properties(self):
        self.a, self.c = self.flaw.dimensions["a"], self.flaw.dimensions["c"]
        self.get_reference_annexes()
        self.get_stress_intensity_factor_solution_by_annex(
            self.stress_intensity_annex)
        super().get_flaw_fad_properties()


def _run_growth(stub):
    histograms = _histograms([0, 0, 4])
    stub.get_approximate_flaw_growth_due_to_histograms(histograms, 1.0)
    stub.get_flaw_growth_due_to_histograms(histograms, 1.0)
    return stub


@_LEGACY_CONCAT
@pytest.mark.parametrize("location, orientation", [
    pytest.param("external_surface", "axial", id="external-axial"),
    pytest.param("internal_surface", "circumferential", id="internal-circ"),
])
def test_a74_growth_completes_with_constant_values(location, orientation):
    # Growth used to overwrite the selection with 'table', which Annex
    # M.7.2.4 and M.7.3.2 reject, so it raised after the other steps passed.
    stub = _run_growth(_AnnexGrowthStub("constant_values", location,
                                        orientation))
    assert len(stub.flaw_growth_df) > 1
    assert set(stub.flaw_growth_df.flaw_location) == {location}
    assert stub.stress_intensity_solution_basis == "constant_values"
    assert stub.stress_intensity_solution_qualified is False
    assert stub.table_lookups == 0
    assert (stub.cfg.default["settings"]["stress_intensity_factor_solution"]
            == "constant_values")


@_LEGACY_CONCAT
def test_a74_explicit_table_selection_still_uses_table_in_growth():
    # Annex M.7.2.2: the approximate step uses the fixed coefficients, the
    # detailed growth step the requested table.
    stub = _AnnexGrowthStub("table", "internal_surface", "axial")
    stub.get_approximate_flaw_growth_due_to_histograms(_histograms([0, 0, 4]),
                                                       1.0)
    assert stub.table_lookups == 0
    assert stub.cfg.default["settings"]["stress_intensity_factor_solution"] == "table"
    stub.get_flaw_growth_due_to_histograms(_histograms([0, 0, 4]), 1.0)
    assert stub.table_lookups > 0
    assert stub.stress_intensity_solution_qualified is True


# --- A72 review: one inapplicable length does not stop a sweep -------------

class _ApplicabilitySweepStub(_SweepStub):
    """Unstable-limit sweep with the real applicability check (B = 10 mm)."""

    def __init__(self, c_array):
        super().__init__(lambda a: a / 2)
        self.cfg.default["settings"].update(
            a_array={"start": 1.0, "end": 3.0, "step": 1.0},
            orientation_array=["axial"], c_array=c_array)

    def get_flaw_fad_properties(self):
        self.a, self.c = self.flaw.dimensions["a"], self.flaw.dimensions["c"]
        self.stress_intensity_annex = "Annex_M_7_2_2"
        self.B, self.ri, self.W = 10.0, 50.0, 1000.0
        self.perform_flaw_dimension_acceptance_check()
        super().get_flaw_fad_properties()


def test_a72_unstable_sweep_records_out_of_range_length():
    # c = 0.5 gives a/c = 2 > 1.0; c = 10 is in range.
    stub = _ApplicabilitySweepStub([0.5, 10.0])
    stub.iterate_flaw_length_for_unstable_limits()
    table = stub.critical_allowable_flaw_df
    assert table.flaw_length.tolist() == [10.0]
    assert table.flaw_depth.tolist() == [2.0]
    [entry] = stub.not_assessed_flaws
    assert entry["flaw_length"] == 0.5 and entry["assessed"] is False
    assert "a/c" in entry["reason"]


def test_a72_unstable_sweep_without_assessable_length_raises():
    with pytest.raises(ValueError, match="No flaw length"):
        _ApplicabilitySweepStub([0.5]).iterate_flaw_length_for_unstable_limits()


@_LEGACY_CONCAT
def test_a72_growth_sweeps_record_out_of_range_length():
    # c = 0.5: a/c = 2 (approximate, a = 1), above the Annex M.7.2.2 limit
    # of 1.0; with no approximate depth the detailed growth has no seed (A78).
    stub = _run_growth(_AnnexGrowthStub("constant_values", "internal_surface",
                                        "axial", c_array=(0.5, 10.0)))
    assert set(stub.approximate_flaw_growth_df.initial_flaw_length) == {10.0}
    assert set(stub.flaw_growth_df.c) == {10.0}
    assert [(e["stage"], e["flaw_length"]) for e in stub.not_assessed_flaws] == [
        ("approximate_flaw_growth", 0.5), ("flaw_growth", 0.5)]
    approximate, detailed = stub.not_assessed_flaws
    assert "a/c" in approximate["reason"]
    assert "initial flaw depth" in detailed["reason"]


@pytest.mark.parametrize("approximate", [True, False],
                         ids=["approximate", "detailed"])
def test_a72_growth_sweep_without_assessable_length_raises(approximate):
    stub = _AnnexGrowthStub("constant_values", "internal_surface", "axial",
                            c_array=(0.5,))
    args = (1.0, 1, 1.0, _histograms([0, 0, 4]), "internal_surface")
    with pytest.raises(ValueError, match="No flaw length"):
        if approximate:
            stub.get_approximate_flaw_growth_solution_for_single_flaw_location(
                *args, 1, "axial")
        else:
            stub.get_flaw_growth_for_single_flaw_location(*args, "axial")


# --- A87: YAML overlay failures --------------------------------------------

def _base(tmp_path):
    base = tmp_path / "base.yml"
    base.write_text(yaml.safe_dump({"pressure": 1000}))
    return base


def test_a87_missing_requested_overlay_raises(tmp_path):
    with pytest.raises(ValueError, match="overlay"):
        yu.ymlInput(str(_base(tmp_path)), str(tmp_path / "missing.yml"))


@pytest.mark.parametrize("text", [
    pytest.param("", id="empty"),
    pytest.param(":\n  - bad-yaml", id="malformed"),
    pytest.param("- 1\n- 2\n", id="not-a-mapping"),
])
def test_a87_invalid_requested_overlay_raises(tmp_path, text):
    update = tmp_path / "update.yml"
    update.write_text(text)
    with pytest.raises(ValueError, match="overlay"):
        yu.ymlInput(str(_base(tmp_path)), str(update))


def test_a87_absent_overlay_and_valid_overlay_still_load(tmp_path):
    base = _base(tmp_path)
    assert yu.ymlInput(str(base)) == {"pressure": 1000}
    update = tmp_path / "update.yml"
    update.write_text(yaml.safe_dump({"pressure": 1500}))
    assert yu.ymlInput(str(base), str(update)) == {"pressure": 1500}
