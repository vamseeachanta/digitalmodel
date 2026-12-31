"""Characterisation tests for the legacy BS 7910 module (#2160).

Pins the behaviour of the pure helper methods in
``asset_integrity.common.BS7910_critical_flaw_limits.BS7910_2013`` and
``fracture_mechanics_components`` around the pandas-2 / ``exit()`` / a-c
range fixes, so the modernisation is behaviour-preserving.  Methods are
exercised unbound on stubs carrying only the attributes each one reads; the
class constructor needs external solution tables and is not run here.

The wall-crossing regressions compare against the shorter in-wall grids
and the geometric limit. Other worked values are derived by hand.
"""

from __future__ import annotations

import logging
import math
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.asset_integrity.common.BS7910_critical_flaw_limits import (
    AttributeDict,
    BS7910_2013,
    _validate_histogram_demand,
)

COLS = ["a_over_B", "a_over_c", "B_over_ri", "theta", "theta_location", "Mm", "Mb"]


def _solution_table():
    return pd.DataFrame(
        [
            [0.2, 0.5, 0.1, 90, "deepest", 1.0, 0.5],
            [0.4, 0.5, 0.1, 90, "deepest", 1.6, 1.1],
            [0.2, 0.5, 0.1, 0, "surface", 9.0, 9.0],  # other theta, ignored
        ],
        columns=COLS,
    )


class TestManualInterpolationUsingFilters:
    """The `DataFrame.append` site (pandas < 2 only) -> `pd.concat`."""

    def test_interpolates_between_bracketing_rows(self):
        # Query a/B = 0.3 sits midway between the 0.2 and 0.4 rows.
        # Both coefficients must be halfway between their two endpoints.
        M_m, M_b = BS7910_2013.dataframe_manual_interpolation_using_filters(
            None, 0.1, 0.3, 0.5, _solution_table(), 90, "deepest"
        )
        assert M_m == pytest.approx(1.3, abs=1e-12)
        assert M_b == pytest.approx(0.8, abs=1e-12)

    def test_three_independent_coordinates(self):
        # A multilinear field is recovered exactly, including cross terms.
        df = pd.DataFrame([
            [x, y, z, 90, "Depth", x + y * z, x * y + z]
            for x in (0.2, 0.4) for y in (0.4, 0.8) for z in (0.1, 0.2)
        ], columns=COLS)
        result = BS7910_2013.dataframe_manual_interpolation_using_filters(
            None, 0.15, 0.25, 0.7, df, 90, "Depth"
        )
        assert result == pytest.approx((0.355, 0.325))

    def test_exact_table_point_returns_table_values(self):
        M_m, M_b = BS7910_2013.dataframe_manual_interpolation_using_filters(
            None, 0.1, 0.2, 0.5, _solution_table(), 90, "deepest"
        )
        assert M_m == pytest.approx(1.0)
        assert M_b == pytest.approx(0.5)

    @pytest.mark.parametrize("depth", [0.1, 0.9, float("nan"), None, True])
    def test_no_solution_outside_supplied_table(self, depth):
        with pytest.raises((ValueError, TypeError), match="a_over_B"):
            BS7910_2013.dataframe_manual_interpolation_using_filters(
                None, 0.1, depth, 0.5, _solution_table(), 90, "deepest"
            )

    def test_input_table_not_mutated(self):
        df = _solution_table()
        before = df.copy()
        BS7910_2013.dataframe_manual_interpolation_using_filters(
            None, 0.1, 0.3, 0.5, df, 90, "deepest"
        )
        pd.testing.assert_frame_equal(df, before)


class TestReferenceAnnexes:
    """The two `exit()` calls -> raised exceptions."""

    @staticmethod
    def _stub(orientation, location):
        return SimpleNamespace(
            flaw=SimpleNamespace(
                geometry="thin_pipe", orientation=orientation, location=location
            )
        )

    @pytest.mark.parametrize(
        "orientation, location, si, rs",
        [
            ("axial", "internal_surface", "Annex_M_7_2_2", "Annex_P_9_2"),
            ("axial", "external_surface", "Annex_M_7_2_4", "Annex_P_9_4"),
            ("axial", "embedded", "Annex_M_7_3_6", "Annex_P_10_6"),
            ("circumferential", "internal_surface", "Annex_M_7_3_2", "Annex_P_10_2"),
            ("circumferential", "external_surface", "Annex_M_7_3_4", "Annex_P_10_4"),
            ("circumferential", "embedded", "Annex_M_7_3_6", "Annex_P_10_6"),
        ],
    )
    def test_known_combinations_resolve(self, orientation, location, si, rs):
        stub = self._stub(orientation, location)
        BS7910_2013.get_reference_annexes(stub)
        assert stub.stress_intensity_annex == si
        assert stub.reference_stress_annex == rs

    @pytest.mark.parametrize("field", ["geometry", "orientation"])
    def test_unknown_route(self, field):
        stub = self._stub("axial", "internal_surface")
        setattr(stub.flaw, field, "")
        with pytest.raises(ValueError, match=field):
            BS7910_2013.get_reference_annexes(stub)

    @pytest.mark.parametrize("orientation", ["axial", "circumferential"])
    def test_unknown_location_raises_instead_of_exiting(self, orientation):
        stub = self._stub(orientation, "not_a_location")
        with pytest.raises(ValueError, match="not_a_location"):
            BS7910_2013.get_reference_annexes(stub)


class TestFlawDimensionAcceptanceCheck:
    """The a/c range check must test both bounds (was `range[0]` twice)."""

    @staticmethod
    def _stub(a, c, B=10.0, ri=50.0, W=1000.0, annex="Annex_M_7_2_2"):
        return SimpleNamespace(
            stress_intensity_annex=annex,
            a=a,
            c=c,
            B=B,
            ri=ri,
            W=W,
            flaw=SimpleNamespace(location="internal_surface"),
        )

    def test_a_over_c_inside_range_is_acceptable(self, caplog):
        # a/c = 2/4 = 0.5 is inside the Annex M.7.2.2 range [0.05, 1.0]
        with caplog.at_level(logging.INFO):
            BS7910_2013.perform_flaw_dimension_acceptance_check(self._stub(2.0, 4.0))
        assert "a/c check acceptable" in caplog.text
        assert "flaw a/c" not in caplog.text

    # #3279 A72: an out-of-range flaw raises instead of only logging.
    def test_a_over_c_above_range_is_rejected(self):
        # a/c = 6/4 = 1.5 exceeds the upper bound 1.0
        with pytest.raises(ValueError, match=r"a/c = 1\.5 outside"):
            BS7910_2013.perform_flaw_dimension_acceptance_check(self._stub(6.0, 4.0))

    def test_a_over_c_below_range_is_rejected(self):
        # a/c = 0.1/4 = 0.025 is below the lower bound 0.05
        with pytest.raises(ValueError, match=r"a/c = 0\.025 outside"):
            BS7910_2013.perform_flaw_dimension_acceptance_check(self._stub(0.1, 4.0))


class TestMakeInitialFlawMonotonous:
    """The `df.ix` site (removed in pandas 1.0) -> `df.loc`."""

    def test_depth_is_clipped_to_running_minimum_after_sorting(self):
        from digitalmodel.asset_integrity.common.fracture_mechanics_components import (
            FractureMechanicsComponents,
        )

        df = pd.DataFrame(
            {"final_flaw_length": [3.0, 1.0, 2.0], "final_flaw_depth": [4.0, 7.0, 6.0]}
        )
        # sorted by length: (1, 7), (2, 6), (3, 4) -> depth already
        # non-increasing, unchanged.
        out = FractureMechanicsComponents.make_initial_flaw_monotonous(None, df)
        assert list(out["final_flaw_length"]) == [1.0, 2.0, 3.0]
        assert list(out["final_flaw_depth"]) == [7.0, 6.0, 4.0]

        df = pd.DataFrame(
            {"final_flaw_length": [1.0, 2.0, 3.0], "final_flaw_depth": [5.0, 7.0, 6.0]}
        )
        # row 1: 7 > 5 -> 5; row 2: 6 > 5 -> 5
        out = FractureMechanicsComponents.make_initial_flaw_monotonous(None, df)
        assert list(out["final_flaw_depth"]) == [5.0, 5.0, 5.0]


@pytest.mark.parametrize("column", ["final_flaw_length", "final_flaw_depth"])
@pytest.mark.parametrize("bad", [float("nan"), None, True, "9", -1, float("inf")])
def test_invalid_flaw_dimensions_cannot_set_the_envelope(column, bad):
    from digitalmodel.asset_integrity.common.fracture_mechanics_components import (
        FractureMechanicsComponents,
    )

    df = pd.DataFrame({"final_flaw_length": [10, 20, 30], "final_flaw_depth": [2, 1, 8]})
    df[column] = [2, bad, 8]
    with pytest.raises(ValueError, match=column):
        FractureMechanicsComponents.make_initial_flaw_monotonous(None, df)


def test_saved_initial_depth_is_not_the_depth_at_end_of_life(tmp_path):
    from digitalmodel.asset_integrity.common.data import AttributeDict
    from digitalmodel.asset_integrity.common.fracture_mechanics_components import (
        FractureMechanicsComponents,
    )

    growth = object.__new__(BS7910_2013)
    growth.flaw_growth_df = pd.DataFrame({
        "component": "pipe", "flaw_location": "internal", "flaw_orientation": "axial",
        "final_flaw_length": 10, "service_life": [0, 5, 10], "final_flaw_depth": [1, 2, 4]})
    growth.approximate_flaw_growth_df = pd.DataFrame()
    components = object.__new__(FractureMechanicsComponents)
    components.cfg = growth.cfg = AttributeDict(
        Analysis={"result_folder": str(tmp_path) + "/", "file_name": "run"},
        loading={"histograms": {"from_xlsx": [{"component_index": [0]}]}},
        default={"settings": {"location_array": ["internal"], "orientation_array": ["axial"],
                              "service_life": {"values": [10]},
                              "flaw_growth_properties_columns": growth.flaw_growth_df.columns}})
    components.histograms_df = pd.DataFrame(columns=["pipe"])
    components.bs7910_2013_flaw_growth = growth
    components.bs7910_2013_critical_flaw = SimpleNamespace(
        result={"internal": {"fracture_limit": pd.DataFrame()}})
    components.fad = {"option_1": pd.DataFrame()}
    components.get_initial_allowable_flaw_for_life()
    components.save_result_tables()

    # Ten years remaining at year 10 - 10 = 0 means a starting depth of 1 mm.
    initial = pd.read_csv(tmp_path / "run_time_marching_min_initial_flaw.csv")
    assert initial[["service_life", "final_flaw_depth"]].values.tolist() == [[10, 1]]
    history = pd.read_csv(tmp_path / "run_flaw_growth.csv")
    assert history.final_flaw_depth.tolist() == [1, 2, 4]


@pytest.fixture
def pipe():
    """Synthetic pipe with a 10 mm wall. Bypass only the workbook load."""
    s = BS7910_2013.__new__(BS7910_2013)
    settings = dict(
        scf_bending=1.0, ctod=0.002, stress_intensity_factor_solution="constant_values",
        theta_array=[90], orientation_array=["axial"], save_detailed_results=False,
        fad_properties_columns="geometry orientation location theta flaw_depth c K_r L_r K_r_allowable".split(),
    )
    s.cfg = AttributeDict(
        Outer_Pipe={"Geometry": {"Design_WT": 10 / 25.4},
                    "Material": {"Material": "steel", "Material_Grade": "X"}},
        pipe_properties={"geometry": {"Nominal_ID": 100 / 25.4, "Nominal_OD": 120 / 25.4}},
        Material={"steel": {"E": 30e6, "Poissionsratio": 0.3,
                            "Grades": {"X": {"SMYS": 60000, "SMUS": 75000}}}},
        default={"settings": settings},
        loading={
            "primary_membrane_stress": dict(value=0, membrane_factor=1, bending_factor=0),
            "secondary_membrane_stress": dict(stress_to_yield={"axial": 0.5, "circumferential": 0},
                                              bending_factor=0),
            "histograms": {"from_xlsx": [{"component_index": [1]}]},
        },
        paris_curve=dict(transfer_delta_K=100, A_1=1e-8, m_1=3, A_2=1e-7, m_2=2),
    )
    s.flaw = AttributeDict(geometry="thin_pipe", orientation="axial", location="internal_surface",
                           theta=90, dimensions=dict(a=3.0, c=6.0, p=1.0))
    s.init_assign_key_properties()
    s.critical_allowable_flaw_df = pd.DataFrame(columns=settings["fad_properties_columns"])
    return s


def test_secondary_half_yield_exceeds_toughness(pipe):
    # psi to MPa from the exact pound-force and inch definitions.
    psi = 0.45359237 * 9.80665 / 0.0254**2 / 1e6
    pipe.get_flaw_fad_properties()
    pipe.get_K_r_allowable()
    expected = 0.932 * 0.5 * 60000 * psi * math.sqrt(math.pi * 3)
    assert pipe.K_I == pytest.approx(expected)
    assert pipe.K_r == pytest.approx(expected / 553.464517518)
    assert pipe.K_r > pipe.K_r_allowable == 1


@pytest.mark.parametrize("value", [math.nan, True, None, ""])
def test_missing_secondary_stress_cannot_disappear(pipe, value):
    pipe.cfg.loading["secondary_membrane_stress"]["stress_to_yield"]["axial"] = value
    with pytest.raises((TypeError, ValueError), match="stress_to_yield"):
        pipe.get_flaw_fad_properties()


def test_invalid_primary_factor_does_not_zero_the_load(pipe):
    pipe.cfg.loading["primary_membrane_stress"].update(value=10000, membrane_factor=False)
    with pytest.raises((TypeError, ValueError), match="membrane_factor"):
        pipe.get_flaw_fad_properties()


@pytest.mark.parametrize("field", ["Design_WT", "Nominal_OD", "Nominal_ID"])
def test_zero_pipe_dimension(pipe, field):
    pipe.flaw.update(location="external_surface", orientation="circumferential")
    geometry = (pipe.cfg.Outer_Pipe["Geometry"] if field == "Design_WT"
                else pipe.cfg.pipe_properties["geometry"])
    geometry[field] = 0
    with pytest.raises(ValueError, match=field):
        pipe.get_flaw_fad_properties()


def test_negative_scf_cannot_reverse_growth(pipe):
    pipe.cfg.default["settings"]["scf_bending"] = -1
    pipe.delta_P_b = 10
    with pytest.raises(ValueError, match="scf_bending"):
        pipe.get_flaw_growth_from_one_cycle()


def test_collapse_cutoff_overrides_negative_kr(pipe):
    # Lr = 2 / (3 * (1 - 0.8/2)^2) > (60+75)/(2*60) = 1.125.
    pipe.flaw.update(location="external_surface", orientation="circumferential")
    pipe.cfg.loading["primary_membrane_stress"].update(value=60000, membrane_factor=0, bending_factor=1)
    with pytest.raises(ValueError, match="no allowable flaw"):
        pipe.iterate_flaw_length_for_unstable_limits_for_single_c_value(1, 8, 1, 10)
    assert pipe.L_r == pytest.approx(2 / (3 * 0.6**2))
    assert pipe.K_r < 0 and pipe.K_r_allowable == 0


@pytest.mark.parametrize("angles", [[0, 90], [90, 0]])
def test_each_angle_uses_the_full_depth_grid(pipe, angles):
    pipe.flaw.update(location="external_surface", orientation="circumferential")
    pipe.cfg.default["settings"]["theta_array"] = angles
    pipe.cfg.loading["primary_membrane_stress"]["value"] = 30000
    pipe.iterate_flaw_length_for_unstable_limits_for_single_c_value(7, 1, 1, 8)
    # At 0 degrees Kr = 0.8708 < 0.9307 at 3 mm and 1.1306 > 0.9270 at 4 mm.
    assert pipe.critical_allowable_flaw_df.set_index("theta").flaw_depth.to_dict() == {0: 3, 90: 1}


@pytest.fixture
def embedded():
    """Default fracture_mechanics.yml pipe without external workbooks."""
    path = Path(__file__).parent / "test_data" / "fracture_mechanics.yml"
    cfg = AttributeDict(yaml.safe_load(path.read_text(encoding="utf-8")))
    geometry = cfg.Outer_Pipe["Geometry"]
    od = geometry["Nominal_OD"]
    cfg.pipe_properties = {"geometry": dict(Nominal_OD=od, Nominal_ID=od - 2 * geometry["Design_WT"])}
    cfg.default["settings"]["stress_intensity_factor_solution"] = "constant_values"
    cfg.loading["histograms"]["from_xlsx"][0]["component_index"] = [1]
    solver = BS7910_2013.__new__(BS7910_2013)
    solver.cfg = cfg
    solver.flaw = AttributeDict(cfg.flaw)
    solver.flaw.update(location="embedded", orientation="circumferential")
    solver.init_assign_key_properties()
    return solver


def test_embedded_limit_grid_stops_at_wall(embedded):
    # p + 2a < B gives a < (25.4 - 1) / 2 = 12.2 mm. At c = 5 the
    # wall governs. The other three FAD limits are from the 12 mm grid.
    embedded.iterate_flaw_length_for_unstable_limits()
    depths = embedded.critical_allowable_flaw_df.set_index("flaw_length").flaw_depth
    assert depths.to_dict() == pytest.approx({5: 12.1, 20: 7.2, 100: 3.9, 200: 3.5})
    assert embedded.not_assessed_flaws == []


@pytest.mark.parametrize("start, expected", [(9, 9), (10, None)])
def test_surface_limit_at_wall(pipe, start, expected):
    pipe.flaw.location = "external_surface"
    pipe.cfg.default["settings"].update(
        orientation_array=["circumferential"], c_array=[10], a_array=dict(start=start, end=12, step=1)
    )
    if expected is None:
        with pytest.raises(ValueError, match="reaches wall thickness"):
            pipe.iterate_flaw_length_for_unstable_limits()
    else:
        pipe.iterate_flaw_length_for_unstable_limits()
        assert pipe.critical_allowable_flaw_df.flaw_depth.tolist() == [expected]


@pytest.mark.parametrize("end", [9, 10])
def test_grown_depth_reaching_wall_preserves_life_results(embedded, end):
    settings = embedded.cfg.default["settings"]
    settings["c_array"] = [20]
    settings["a_array"]["end"] = end
    # Synthetic 100 MPa midpoint. At 10 mm the five-year extent exceeds
    # 25.4 mm. Both grids must retain the 9 mm grid's life selections.
    histogram = pd.DataFrame({"bins": [0, 200000], "A": [4000, 0]})
    args = (1, 1, settings["factor_of_safety"], histogram, "embedded")
    embedded.approximate_flaw_growth_df = (
        embedded.get_approximate_flaw_growth_solution_for_single_flaw_location(
            *args, 5, "circumferential"
        )
    )
    embedded.flaw_growth_df = embedded.get_flaw_growth_for_single_flaw_location(
        *args, "circumferential"
    )
    embedded.get_initial_allowable_flaw_for_life(histogram)
    depths = embedded.initial_allowable_flaw_df.set_index("service_life").final_flaw_depth
    assert depths.to_dict() == pytest.approx({2: 6.414369, 5: 5.395564}, abs=1e-6)


def test_smallest_grown_depth_reaches_wall(embedded):
    settings = embedded.cfg.default["settings"]
    settings["c_array"] = [20]
    settings["a_array"]["start"] = 10
    histogram = pd.DataFrame({"bins": [0, 200000], "A": [4000, 0]})
    # At a = 10 mm, 30,000 cycles add 30,000 * 8.289e-5 = 2.487 mm.
    with pytest.raises(ValueError, match="reaches wall thickness"):
        embedded.get_approximate_flaw_growth_solution_for_single_flaw_location(
            1, 1, 3, histogram, "embedded", 5, "circumferential"
        )


def test_detailed_growth_stops_between_bins_at_wall(embedded):
    embedded.cfg.default["settings"]["c_array"] = [20]
    embedded.cfg.default["settings"]["service_life"]["solution_step"] = 1
    embedded.cfg.loading["primary_membrane_stress"]["value"] = 0
    embedded.cfg.loading["secondary_membrane_stress"]["stress_to_yield"]["circumferential"] = 0
    embedded.approximate_flaw_growth_df = pd.DataFrame(
        [["A", "embedded", "circumferential", 20, 8]],
        columns="component flaw_location flaw_orientation initial_flaw_length initial_flaw_depth".split(),
    )
    # Seed = 0.75 * 8 = 6 mm. The first bin in year two grows the flaw
    # beyond 12.2 mm before the next nonzero bin can be evaluated.
    histogram = pd.DataFrame({"bins": [0, 200000], "A": [40000, 2]})
    rows = embedded.get_flaw_growth_for_single_flaw_location(
        1, 1, 3, histogram, "embedded", "circumferential"
    )
    assert rows.service_life.tolist() == [0, 1]
    assert rows.final_flaw_depth.tolist() == pytest.approx([6, 9.47454])
    assert rows.attrs["not_assessed"] == []


def test_decimal_depth_grid_includes_last_point(pipe):
    pipe.cfg.default["settings"].update(c_array=[2], a_array=dict(start=0.1, end=0.7, step=0.1))
    pipe.iterate_flaw_length_for_unstable_limits()
    assert len(pipe.fad_properties_df) == 7
    assert pipe.critical_allowable_flaw_df.flaw_depth.iloc[0] == pytest.approx(0.7)


@pytest.mark.parametrize("step", [0, True, None, -1, math.nan])
def test_invalid_depth_step(pipe, step):
    pipe.cfg.default["settings"].update(c_array=[2], a_array=dict(start=0.1, end=0.7, step=step))
    with pytest.raises((TypeError, ValueError), match="step"):
        pipe.iterate_flaw_length_for_unstable_limits()


@pytest.mark.parametrize("field, value", [
    ("a", 0), ("a", 10), ("a", 12), ("a", True), ("c", 0), ("p", -1), ("p", 5),
])
def test_flaw_must_fit_inside_wall(pipe, field, value):
    pipe.flaw.update(location="embedded" if field == "p" else "external_surface",
                     orientation="circumferential")
    pipe.flaw.dimensions[field] = value
    with pytest.raises(ValueError, match="flaw"):
        pipe.get_flaw_fad_properties()


@pytest.mark.parametrize("ctod", [0, True, None, math.nan, ""])
def test_invalid_toughness_input(pipe, ctod):
    pipe.cfg.default["settings"]["ctod"] = ctod
    with pytest.raises((TypeError, ValueError), match="ctod"):
        pipe.get_flaw_fad_properties()


@pytest.mark.parametrize("key, value", [("SMYS", True), ("SMUS", 0), ("E", None), ("Poissionsratio", -1)])
def test_invalid_material(pipe, key, value):
    material = pipe.cfg.Material["steel"]
    (material if key in material else material["Grades"]["X"])[key] = value
    with pytest.raises((TypeError, ValueError), match=key):
        pipe.init_assign_key_properties()
        pipe.get_flaw_fad_properties()


@pytest.mark.parametrize("key, value", [
    ("A_1", -1e-8), ("A_1", True), ("m_1", math.nan), ("transfer_delta_K", math.nan),
    ("A_2", -1e-7), ("m_2", None),
])
def test_invalid_paris_law(pipe, key, value):
    pipe.delta_P_b = 100 if key.endswith("_2") else 10
    pipe.cfg.paris_curve[key] = value
    with pytest.raises((TypeError, ValueError), match=key):
        pipe.get_flaw_growth_from_one_cycle()


@pytest.mark.parametrize("stress, expected", [(10, 9.83949839e-5), (100, 0.00459178952)])
def test_growth_per_cycle(pipe, stress, expected):
    # Range = 0.698 * stress * sqrt(3 pi). Apply 1e-8 range^3 or 1e-7 range^2.
    pipe.delta_P_b = stress
    pipe.get_flaw_growth_from_one_cycle()
    assert pipe.delta_a_per_cycle_stress == pytest.approx(expected)


@pytest.mark.parametrize("factor", [-1, True, None])
def test_invalid_histogram_bending_factor(pipe, factor):
    pipe.cfg.default["settings"].update(
        ctod=0.2, c_array=[6], a_array=dict(start=3, end=3, step=0.1),
        approximate_initial_flaw_properties_columns=(
            "component life geometry orientation location theta initial_flaw_depth c "
            "a_final c_final K_r L_r K_r_allowable"
        ).split(),
    )
    histogram = pd.DataFrame({"bins": [0, 20000], "A": [2000, 0]})
    with pytest.raises((TypeError, ValueError), match="bending_factor"):
        pipe.get_approximate_flaw_growth_solution_for_single_flaw_location(
            factor, 1, 1, histogram, "internal_surface", 1, "axial"
        )


def test_negative_range_cannot_shrink_crack(pipe):
    pipe.flaw.update(location="external_surface", orientation="circumferential",
                     dimensions=dict(a=8, c=10))
    pipe.delta_P_b = 10
    with pytest.raises(ValueError, match="delta_K_I"):
        pipe.get_flaw_growth_from_one_cycle()


@pytest.mark.parametrize("life", [0.2, -1, False, None, math.nan])
def test_remaining_life_includes_exact_decimal_step(pipe, life):
    cols = "component service_life flaw_orientation flaw_location final_flaw_length final_flaw_depth".split()
    pipe.cfg.default["settings"].update(location_array=["internal_surface"], service_life={"values": [0.2, life]},
                                         flaw_growth_properties_columns=cols)
    pipe.flaw_growth_df = pd.DataFrame([
        ["A", t, "axial", "internal_surface", 6, depth]
        for t, depth in [(0, 1), (0.3, 2), (0.4, 3), (0.5, 4), (0.6, 5)]
    ], columns=cols)
    histograms = pd.DataFrame(columns=["bins", "A"])
    if life != 0.2:
        with pytest.raises((TypeError, ValueError), match="service life"):
            pipe.get_initial_allowable_flaw_for_life(histograms)
        return
    pipe.get_initial_allowable_flaw_for_life(histograms)
    # 0.6 - 0.2 = 0.4 years, the last row with at least 0.2 years remaining.
    assert pipe.initial_allowable_flaw_df.final_flaw_depth.iloc[0] == 3


# After-merge read of #8721: each depth sweep stops at its first FAD failure.
_APPROX_COLS = (
    "component life geometry orientation location theta initial_flaw_depth "
    "initial_flaw_length a_final c_final K_r L_r K_r_allowable"
).split()
_GROWTH_COLS = (
    "component service_life geometry flaw_orientation flaw_location theta "
    "final_flaw_depth final_flaw_length K_r L_r K_r_allowable"
).split()


@pytest.mark.parametrize("missing", [math.nan, None])
@pytest.mark.parametrize("growth", [False, True])
def test_missing_length_keeps_both_valid_limits(pipe, growth, missing):
    # At 2 mm Kr = 0.873085 (half-yield case below), with no cycles to grow the flaw.
    settings = pipe.cfg.default["settings"]
    settings.update(c_array=[6, missing, 7], a_array=dict(start=1, end=2, step=1),
                    approximate_initial_flaw_properties_columns=_APPROX_COLS)

    def sweep():
        if growth:
            histogram = pd.DataFrame({"bins": [0, 20000], "A": [0, 0]})
            rows = pipe.get_approximate_flaw_growth_solution_for_single_flaw_location(
                1, 1, 1, histogram, "internal_surface", 1, "axial")
            return rows.initial_flaw_length, rows.initial_flaw_depth, rows.attrs["not_assessed"]
        pipe.iterate_flaw_length_for_unstable_limits()
        rows = pipe.critical_allowable_flaw_df
        return rows.c, rows.flaw_depth, pipe.not_assessed_flaws

    lengths, depths, rejected = sweep()
    assert lengths.tolist() == [6, 7]
    assert depths.tolist() == [2, 2]
    entry, = rejected
    assert not entry["assessed"] and pd.isna(entry["flaw_length"])
    settings["c_array"] = [missing]
    with pytest.raises(ValueError, match="No flaw length"):
        sweep()


def test_limit_kept_when_deeper_flaw_leaves_code_limits(pipe):
    # Kr = 0.932 * 0.5 * 413.685 MPa * sqrt(pi a) / 553.4645 with Lr = 0:
    # 0.873085 at 2 mm passes, 1.069306 at 3 mm fails (Kr scales as sqrt a). At 7 mm a/c = 7/6
    # exceeds the implemented limit of 1.0, which used to discard the whole length.
    pipe.cfg.default["settings"].update(c_array=[6], a_array=dict(start=1, end=7, step=1))
    pipe.iterate_flaw_length_for_unstable_limits()
    assert pipe.critical_allowable_flaw_df.flaw_depth.tolist() == [2]
    assert pipe.fad_properties_df.flaw_depth.tolist() == [1, 2, 3]
    assert pipe.fad_properties_df.K_r.tolist() == pytest.approx([0.617364, 0.873085, 1.069306], abs=1e-6)
    assert pipe.not_assessed_flaws == []


@pytest.mark.parametrize("end", [7, 8])
def test_approximate_sweep_stops_at_first_failure(pipe, end):
    # 1 mm passes (0.797829 <= 0.935174) and 2 mm fails (1.138405 > 0.932101).
    # At 8 mm the external bending range is negative (delta_K = -2.557).
    pipe.cfg.loading["primary_membrane_stress"]["value"] = 30000
    pipe.cfg.default["settings"].update(
        c_array=[10], a_array=dict(start=1, end=end, step=1),
        approximate_initial_flaw_properties_columns=_APPROX_COLS)
    histogram = pd.DataFrame({"bins": [0, 20000], "A": [2000, 0]})
    df = pipe.get_approximate_flaw_growth_solution_for_single_flaw_location(
        1, 1, 1, histogram, "external_surface", 1, "circumferential")
    assert df.initial_flaw_depth.tolist() == [1]
    assert df.K_r.tolist() == pytest.approx([0.797829], abs=1e-6)
    assert df.K_r_allowable.tolist() == pytest.approx([0.935174], abs=1e-6)
    assert pipe.approximate_flaw_growth_for_single_flaw_location_and_length_df.initial_flaw_depth.tolist() == [1, 2]


def test_negative_range_still_rejected_before_any_failure(pipe):
    # 8 mm is the first depth, so no limit is known and the range is refused.
    pipe.cfg.loading["primary_membrane_stress"]["value"] = 30000
    pipe.cfg.default["settings"].update(
        c_array=[10], a_array=dict(start=8, end=8, step=1),
        approximate_initial_flaw_properties_columns=_APPROX_COLS)
    histogram = pd.DataFrame({"bins": [0, 20000], "A": [2000, 0]})
    with pytest.raises(ValueError, match="delta_K_I"):
        pipe.get_approximate_flaw_growth_solution_for_single_flaw_location(
            1, 1, 1, histogram, "external_surface", 1, "circumferential")


def test_wall_penetration_ends_detailed_history(pipe):
    # Embedded, p = 1 mm on a 10 mm wall: 2a + p reaches 10 mm in year 12.
    settings = pipe.cfg.default["settings"]
    settings.update(c_array=[6], a_array=dict(start=3, end=4, step=0.5),
                    approximate_initial_flaw_properties_columns=_APPROX_COLS,
                    flaw_growth_properties_columns=_GROWTH_COLS,
                    service_life=dict(values=[1], solution_step=0.25))
    histogram = pd.DataFrame({"bins": [0, 20000], "A": [4000, 0]})
    args = (1, 1, 1, histogram, "embedded")
    approximate = pipe.get_approximate_flaw_growth_solution_for_single_flaw_location(
        *args, 1, "circumferential")
    pipe.approximate_flaw_growth_df = approximate.rename(
        columns={"location": "flaw_location", "orientation": "flaw_orientation"})
    rows = pipe.get_flaw_growth_for_single_flaw_location(*args, "circumferential")
    assert rows.service_life.tolist()[-3:] == [9, 10, 11]
    assert rows.final_flaw_depth.tolist()[-2:] == pytest.approx([4.330598, 4.462551], abs=1e-6)
    assert len(rows) == 16 and rows.attrs["not_assessed"] == []


@pytest.mark.parametrize("name, value", [
    ("a_nsteps", True), ("a_nsteps", np.bool_(True)), ("a_nsteps", 2.5), ("a_nsteps", 0),
    ("a_nsteps", np.timedelta64(3)), ("a_start", math.nan), ("a_start", None),
    ("a_step", "1"), ("a_step", 1 + 0j), ("c", np.timedelta64(6)), ("c", -6),
    ("c", np.datetime64("2026-01-01")),
])
def test_fracture_sweep_input_domain(pipe, name, value):
    kwargs = dict(a_nsteps=3, a_start=1, a_step=1, c=6)
    kwargs[name] = value
    with pytest.raises((TypeError, ValueError), match=name):
        pipe.iterate_flaw_length_for_unstable_limits_for_single_c_value(**kwargs)


def test_fracture_sweep_accepts_numpy_integers(pipe):
    pipe.iterate_flaw_length_for_unstable_limits_for_single_c_value(
        np.int64(7), np.int32(1), np.int64(1), np.int64(6))
    assert pipe.critical_allowable_flaw_df.flaw_depth.tolist() == [2]


@pytest.mark.parametrize("f_o_s, life", [
    (np.timedelta64(1), 1), (1, np.timedelta64(1)), (np.bool_(True), 1),
    (1, True), (1 + 0j, 1), ("1", 1), (1, None), (1, math.nan),
])
def test_histogram_demand_scalar_domain(f_o_s, life):
    histogram = pd.DataFrame({"bins": [0, 20000], "A": [2000, 0]})
    with pytest.raises((TypeError, ValueError), match="Fatigue"):
        _validate_histogram_demand(histogram, 1, f_o_s, life, "service life")


@pytest.mark.parametrize("counts", [
    [True, False], [np.nan, np.nan], [None, None], ["2000", "0"],
    [np.timedelta64(1), np.timedelta64(0)], [1 + 0j, 0], [-1, 0],
])
def test_histogram_count_domain(counts):
    histogram = pd.DataFrame({"bins": [0, 20000], "A": counts})
    with pytest.raises((TypeError, ValueError), match="cycle counts"):
        _validate_histogram_demand(histogram, 1, 1, 1, "service life")


def test_histogram_demand_accepts_numpy_integers():
    histogram = pd.DataFrame({"bins": [0, 20000], "A": np.array([2000, 0], dtype=np.int64)})
    assert _validate_histogram_demand(histogram, 1, np.int64(1), np.int32(1), "service life") == "HISTOGRAM"
    zero = pd.DataFrame({"bins": [0, 20000], "A": np.zeros(2, dtype=np.int64)})
    assert _validate_histogram_demand(zero, 1, 1, 1, "service life") == "CONFIRMED_ZERO"


def test_saturated_plasticity_correction_prevents_false_pass(pipe):
    pipe.flaw.update(location="external_surface", orientation="circumferential")
    pipe.flaw.dimensions.update(a=6.5, c=8)
    pipe.cfg.default["settings"]["ctod"] = 0.02
    pipe.cfg.loading["primary_membrane_stress"].update(
        value=6000, membrane_factor=0, bending_factor=1)
    pipe.cfg.loading["secondary_membrane_stress"]["stress_to_yield"]["circumferential"] = 0.9
    pipe.get_flaw_fad_properties()
    pipe.get_K_r_allowable()
    # Interaction ratio = 304.337 * 0.131836 / 5.16958 = 7.76 > 5.2.
    # Below Lr = 0.8 the engine's full 0.25 plateau adds to KI / Kmat.
    assert pipe.K_r == pytest.approx(1398.624612 / 1750.208479 + 0.25)
    assert pipe.K_r_allowable == pytest.approx(0.995681)
    with pytest.raises(ValueError, match="no allowable flaw"):
        pipe.iterate_flaw_length_for_unstable_limits_for_single_c_value(1, 6.5, 1, 8)


@pytest.mark.parametrize("lr, expected", [(0.5, 0.25), (0.9, 0.15), (1.05, 0)])
def test_plasticity_plateau_and_taper(pipe, lr, expected):
    # At Lr = 0.5 the ratio is exactly 5.2. At 0.9 the taper is 4*(1.05-0.9).
    pipe.Y_sigma_primary, pipe.Y_sigma_secondary, pipe.L_r = 20, 208, lr
    pipe.get_plasticity_correction()
    assert pipe.plasticity_correction == pytest.approx(expected)


def test_zero_reference_load_with_positive_crack_opening(pipe):
    # Interaction ratio = 100 * Lr / 20 tends to zero. Both V options are >= 1.
    pipe.Y_sigma_primary, pipe.Y_sigma_secondary, pipe.L_r = 20, 100, 0
    pipe.get_plasticity_correction()
    assert (pipe.plasticity_correction, pipe.V) == (0, 1)
    pipe.L_r = -0.1
    with pytest.raises(ValueError, match="L_r"):
        pipe.get_plasticity_correction()


@pytest.mark.parametrize("angle", [-30, 210, 360])
def test_external_surface_angle_must_lie_on_semiellipse(pipe, angle):
    pipe.flaw.update(location="external_surface", orientation="circumferential", theta=angle)
    pipe.cfg.loading["primary_membrane_stress"]["value"] = 20000
    # Depth = a sin(theta) must stay on the in-wall half of the ellipse.
    with pytest.raises(ValueError, match="theta"):
        pipe.get_flaw_fad_properties()


def test_detailed_table_rechecks_approximate_seed_before_year_zero(pipe):
    pipe.cfg.default["settings"].update(
        c_array=[6], ctod=0.004, stress_intensity_factor_solution="table",
        flaw_growth_properties_columns=_GROWTH_COLS,
        service_life=dict(values=[1], solution_step=1))
    # Synthetic table. Seed a = 0.75 * 4 = 3 mm, Kmat = 553.464518 * sqrt(2).
    # Mm = 1.4 gives Kr = 1.4 * 206.843 * sqrt(3*pi) / Kmat = 1.13579 > 1.
    pipe.approximate_flaw_growth_df = pd.DataFrame(
        [["A", "internal_surface", "axial", 6, 4]],
        columns="component flaw_location flaw_orientation initial_flaw_length initial_flaw_depth".split())
    pipe.stress_intensity_solution_tables = {"Table_M_2": pd.DataFrame(
        [[0.3, 0.5, 0.2, t, "", 1.4, 0.5] for t in (0, 90)], columns=COLS)}
    histogram = pd.DataFrame({"bins": [0, 1000], "A": [0, 0]})
    with pytest.raises(ValueError, match="seed"):
        pipe.get_flaw_growth_for_single_flaw_location(
            1, 1, 1, histogram, "internal_surface", "axial")
    assert pipe.K_r == pytest.approx(1.135793)
    assert pipe.flaw_growth_for_single_flaw_location_df.empty
