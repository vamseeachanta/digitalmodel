"""Static excursion stress for a buoyancy layout, built from the existing kernel.

All riser, layout and section values are invented test inputs, not design data.
Expected values are hand calculations from the returned static forces.
"""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.parametric.atlas import Atlas, Axis
from digitalmodel.riser_configuration_screen.static import lazy_wave_offsets
from digitalmodel.riser_fatigue.buoyancy_screening import (
    BuoyancyLayout,
    ConstraintLimits,
    rank_buoyancy_candidates,
)
from digitalmodel.riser_fatigue.excursion_response import (
    RiserSection,
    screen_buoyancy_atlas,
    static_excursion_response,
)

RISER = {
    "water_depth_m": 1500.0,
    "submerged_weight_n_m": 1000.0,
    "grounded_length_m": 500.0,
    "hangoff_angle_deg": 10.0,
}
OFFSETS = {"near": -50.0, "far": 50.0, "cross": {"x_m": 0.0, "y_m": 50.0}}
SECTION = RiserSection(0.25, 0.02, 2.07e11)
# The kernel's own buoyed start and length for sag 0.1, hog 0.4, factor 2.
BASE = lazy_wave_offsets(
    {**RISER, "sag_fraction": 0.1, "hog_fraction": 0.4, "buoyancy_factor": 2.0}, [0.0]
)[0]
START, BUOYED = BASE["buoyed_start_m"], BASE["buoyed_length_m"]


def layout(factor=2.0, count=10, spacing=0.0):
    length = (BUOYED - spacing * (count - 1)) / count
    uplift = factor * RISER["submerged_weight_n_m"] * BUOYED / count
    return BuoyancyLayout(count, length, spacing, uplift, START)


def response(item=None, **kwargs):
    args = dict(riser=RISER, offsets=OFFSETS, section=SECTION, station_spacing_m=5.0,
                touchdown_margin_m=50.0, source="synthetic test inputs")
    args.update(kwargs)
    return static_excursion_response(item or layout(), **args)


def test_layout_maps_to_the_kernel_shape_and_hand_stress():
    result = response()
    rows = dict(zip(OFFSETS, lazy_wave_offsets(
        {**RISER, "sag_fraction": 0.1, "hog_fraction": 0.4, "buoyancy_factor": 2.0},
        list(OFFSETS.values()))))
    area = math.pi / 4 * (0.25**2 - 0.21**2)
    arc = np.asarray(result.arc_length_m)
    for excursion in result.excursions:
        row = rows[excursion.name]
        horizontal = row["horizontal_tension_n"]
        # Last station lies on the seabed: tension H, no curvature.
        assert excursion.stress_MPa[-1] == pytest.approx(horizontal / area / 1e6, rel=1e-6)
        # The independently refitted shape can differ by more than one ulp.
        # Locate the inserted triplet and check its centre against the kernel.
        centres = np.flatnonzero((np.nextafter(arc[:-2], np.inf) == arc[1:-1])
                                 & (np.nextafter(arc[1:-1], np.inf) == arc[2:])) + 1
        i = min(centres, key=lambda j: abs(arc[j] - row["suspended_length_m"]))
        assert arc[i] == pytest.approx(row["suspended_length_m"], abs=1e-5)
        # The next station is grounded: the catenary has no bending stiffness.
        assert excursion.stress_MPa[i + 1] == pytest.approx(horizontal / area / 1e6)
        expected = (horizontal / area + 2.07e11 * 1000.0 / horizontal * 0.125) / 1e6
        assert excursion.stress_MPa[i] == pytest.approx(expected, rel=1e-3)
        assert excursion.top_tension_N == pytest.approx(row["top_tension_n"], rel=1e-6)
        assert excursion.hog_bend_radius_m == pytest.approx(row["hog_radius_m"], rel=1e-6)
        assert excursion.interference_clearance_m is None
    touchdowns = [rows[n]["suspended_length_m"] for n in OFFSETS]
    lo, hi = result.touchdown_interval_m
    assert lo == pytest.approx(min(touchdowns) - 50.0)
    assert hi == pytest.approx(max(touchdowns) + 50.0)
    assert arc[-1] == pytest.approx(BASE["suspended_length_m"] + 500.0)


def test_responses_rank_and_buoyancy_moves_the_objective():
    layouts = {"low": layout(1.6, spacing=10.0), "high": layout(2.4, spacing=10.0)}
    atlas = Atlas(basename="slwr", atlas_id="synthetic", physics="static",
                  response="unused", axes=[Axis("net_buoyancy_per_module_N",
                  grid=[v.net_buoyancy_per_module_N for v in layouts.values()])],
                  grid=pd.DataFrame([{"case_id": k, **v.to_dict(), "unused": 0.0}
                                     for k, v in layouts.items()]))
    limits = ConstraintLimits(1e8, 1.0, 0.0, 0.0, "synthetic limits")
    ranked = rank_buoyancy_candidates(
        atlas, {k: response(v) for k, v in layouts.items()}, limits)
    objectives = {c.case_id: c.objective_MPa for c in ranked.candidates}
    assert objectives["low"] != pytest.approx(objectives["high"], rel=1e-3)
    # Interference is not computed, so the rows stay unranked, never silently passed.
    assert all(c.constraint_status == "NOT_EVALUATED" for c in ranked.candidates)


def test_numpy_integer_and_float_inputs_are_accepted():
    result = response(riser={k: np.float32(v) if k != "water_depth_m" else np.int32(v)
                             for k, v in RISER.items()}, station_spacing_m=np.int32(5))
    assert len(result.excursions) == 3


def test_station_spacing_on_an_exact_step_keeps_the_step():
    total = BASE["suspended_length_m"] + 500.0
    result = response(station_spacing_m=total / 700 * (1 - 1e-12))  # float noise, as from 0.1 steps
    # The regular grid is retained alongside the two sides of every touchdown.
    arc = np.asarray(result.arc_length_m)
    assert np.isin(np.linspace(0, arc[-1], 701), arc).all()
    assert len(arc) == 701 + 3 * len(OFFSETS)


@pytest.mark.parametrize("factor", [0.5, 1.0, 1.0 + 1e-12, 0.1 * 10])
def test_insufficient_or_neutral_buoyancy_is_refused(factor):
    with pytest.raises(ValueError, match="uplift does not exceed"):
        response(layout(factor))


@pytest.mark.parametrize("bad", [True, np.bool_(True), float("nan"), None, "5",
                                 1 + 0j, -1.0, 0.0, float("inf")])
@pytest.mark.parametrize("field", ["station_spacing_m", "touchdown_margin_m",
                                   "water_depth_m", "submerged_weight_n_m",
                                   "grounded_length_m", "hangoff_angle_deg",
                                   "outer_diameter_m", "near"])
def test_malformed_inputs_are_refused(field, bad):
    if field == "touchdown_margin_m" and bad == 0.0:
        return  # zero margin is allowed
    if field == "near" and bad in (-1.0, 0.0):
        return  # offsets are signed
    with pytest.raises(ValueError):
        if field in RISER:
            response(riser={**RISER, field: bad})
        elif field == "outer_diameter_m":
            RiserSection(bad, 0.02, 2.07e11)
        elif field == "near":
            response(offsets={**OFFSETS, "near": bad})
        else:
            response(**{field: bad})


def test_missing_excursion_or_field_or_source_is_refused():
    with pytest.raises(ValueError):
        response(offsets={"near": -50.0, "far": 50.0})
    with pytest.raises(ValueError):
        response(riser={k: v for k, v in RISER.items() if k != "grounded_length_m"})
    with pytest.raises(ValueError):
        response(offsets={**OFFSETS, "cross": {"x_m": 0.0}})
    with pytest.raises(ValueError):
        response(source=" ")
    with pytest.raises(ValueError):
        RiserSection(0.25, 0.125, 2.07e11)  # wall at half the diameter: no bore


CLEAR = {"near": 30.0, "far": 30.0, "cross": 30.0}


def _atlas(layouts):
    return Atlas(basename="slwr", atlas_id="synthetic", physics="static",
                 response="unused", axes=[Axis("net_buoyancy_per_module_N",
                 grid=sorted(v.net_buoyancy_per_module_N for v in layouts.values()))],
                 grid=pd.DataFrame([{"case_id": k, **v.to_dict(), "unused": 0.0}
                                    for k, v in layouts.items()]))


def _screen(layouts, clearance=None, limits=None):
    clearance = {k: CLEAR for k in layouts} if clearance is None else clearance
    return screen_buoyancy_atlas(
        _atlas(layouts), RISER, OFFSETS, SECTION, 5.0, 50.0,
        limits or ConstraintLimits(1e8, 1.0, 0.0, 10.0, "synthetic limits"),
        "synthetic test inputs", clearance)


def test_supplied_interference_clearance_lets_the_atlas_rank():
    layouts = {"low": layout(1.8), "high": layout(2.4), "short": layout(0.5)}
    result = _screen(layouts)
    rows = {c.case_id: c for c in result.candidates}
    assert {rows["low"].rank, rows["high"].rank} == {1, 2}
    assert rows["low"].objective_MPa == pytest.approx(
        rank_buoyancy_candidates(_atlas({"low": layouts["low"]}), {"low": response(
            layouts["low"], interference_clearance_m=CLEAR)},
            ConstraintLimits(1e8, 1.0, 0.0, 10.0, "s")).candidates[0].objective_MPa)
    # Insufficient buoyancy stays in the set, unranked, with the solver's reason.
    assert rows["short"].rank is None
    assert any("uplift does not exceed" in r for r in rows["short"].reasons)
    assert "SCREEN" in rows["short"].validity_boundary


def test_clearance_on_the_limit_passes_and_below_it_violates():
    layouts = {"a": layout(2.0)}
    noisy = sum([0.1] * 100) * (1 - 1e-12)  # 10 m built from 0.1 steps, a hair under
    on = _screen(layouts, {"a": {n: noisy for n in OFFSETS}}).candidates[0]
    assert on.constraint_status == "FEASIBLE" and on.rank == 1
    below = _screen(layouts, {"a": {**CLEAR, "cross": 9.999}}).candidates[0]
    assert below.constraint_status == "VIOLATED" and below.rank is None


def test_candidate_without_clearance_stays_not_evaluated():
    result = _screen({"a": layout(2.0), "b": layout(2.2)}, {"a": CLEAR})
    rows = {c.case_id: c for c in result.candidates}
    assert rows["a"].rank == 1
    assert rows["b"].constraint_status == "NOT_EVALUATED" and rows["b"].rank is None


@pytest.mark.parametrize("bad", [True, np.bool_(True), float("nan"), None, "5",
                                 1 + 0j, float("inf")])
def test_malformed_clearance_is_refused(bad):
    with pytest.raises(ValueError):
        response(interference_clearance_m={**CLEAR, "far": bad})
    with pytest.raises(ValueError):
        _screen({"a": layout(2.0)}, {"a": {**CLEAR, "far": bad}})


def test_clearance_names_must_match_the_excursions_and_atlas():
    with pytest.raises(ValueError):
        response(interference_clearance_m={"near": 30.0, "far": 30.0})
    with pytest.raises(ValueError):
        response(interference_clearance_m={**CLEAR, "extra": 30.0})
    with pytest.raises(ValueError):
        _screen({"a": layout(2.0)}, {"zzz": CLEAR})


def test_numpy_clearance_and_signed_overlap_are_accepted():
    result = response(interference_clearance_m={"near": np.int32(30), "far": np.float32(5),
                                                "cross": -2.0})
    assert [e.interference_clearance_m for e in result.excursions] == [30.0, 5.0, -2.0]
    assert all(type(e.interference_clearance_m) is float for e in result.excursions)


def test_a_node_whose_excursion_does_not_converge_stays_unranked():
    # Factor 1.55 passes the mean-position fit, but its near excursion does not converge.
    with pytest.raises(ValueError, match="did not converge"):
        response(layout(1.55))
    layouts = {"weak": layout(1.55), "a": layout(2.0), "b": layout(2.4)}
    rows = {c.case_id: c for c in _screen(layouts).candidates}
    assert rows["weak"].rank is None
    assert rows["weak"].reasons == (
        "Static response not built: fixed-buoyancy excursion did not converge",)
    alone = {k: _screen({k: layouts[k]}).candidates[0].objective_MPa for k in ("a", "b")}
    assert alone["a"] < alone["b"]
    assert (rows["a"].rank, rows["b"].rank) == (1, 2)
    assert [rows[k].objective_MPa for k in ("a", "b")] == [alone["a"], alone["b"]]


TIMES = [np.timedelta64(5, "s"), np.datetime64("2026-01-01"), pd.Timestamp("2026-01-01"),
         pd.Timedelta(5, "s"), np.ma.masked, np.ma.array(5.0, mask=True), pd.NA]


@pytest.mark.parametrize("angle", [95.0, 90.0, 0.0, -10.0])
def test_hangoff_angle_outside_0_to_90_raises_for_the_atlas(angle):
    with pytest.raises(ValueError, match="hangoff_angle_deg"):
        screen_buoyancy_atlas(
            _atlas({"a": layout(2.0)}), {**RISER, "hangoff_angle_deg": angle}, OFFSETS,
            SECTION, 5.0, 50.0, ConstraintLimits(1e8, 1.0, 0.0, 10.0, "s"), "s", {})


@pytest.mark.parametrize("bad", [True, np.bool_(True), float("nan"), None, "5", "", 1 + 0j,
                                 *TIMES])
@pytest.mark.parametrize("field", ["water_depth_m", "hangoff_angle_deg", "near",
                                   "station_spacing_m", "touchdown_margin_m", "clearance"])
def test_malformed_shared_inputs_raise_for_the_atlas(field, bad):
    args = [_atlas({"a": layout(2.0)}), RISER, OFFSETS, SECTION, 5.0, 50.0,
            ConstraintLimits(1e8, 1.0, 0.0, 10.0, "s"), "s", {"a": CLEAR}]
    if field in RISER:
        args[1] = {**RISER, field: bad}
    elif field == "near":
        args[2] = {**OFFSETS, "near": bad}
    elif field == "clearance":
        args[8] = {"a": {**CLEAR, "far": bad}}
    else:
        args[4 if field == "station_spacing_m" else 5] = bad
    with pytest.raises(ValueError):
        screen_buoyancy_atlas(*args)


def test_malformed_atlas_structure_raises_value_error():
    limits = ConstraintLimits(1e8, 1.0, 0.0, 10.0, "s")
    good = _atlas({"a": layout(2.0)})
    def screen(atlas=good, offsets=OFFSETS, section=SECTION):
        return screen_buoyancy_atlas(atlas, RISER, offsets, section, 5.0, 50.0, limits,
                                     "s", {})
    for column in ("case_id", "buoyancy_start_m"):
        atlas = _atlas({"a": layout(2.0)})
        atlas.grid = atlas.grid.drop(columns=column)
        with pytest.raises(ValueError):
            screen(atlas)
    with pytest.raises(ValueError):
        screen(offsets=None)
    with pytest.raises(ValueError):
        screen(section=(0.25, 0.02, 2.07e11))
    with pytest.raises(ValueError):
        screen(atlas=good.grid)
    good.grid = None
    with pytest.raises(ValueError, match="grid"):
        screen()
    atlas = _atlas({"a": layout(2.0), "b": layout(2.4)})
    atlas.grid.loc[1, "module_length_m"] = float("nan")
    with pytest.raises(ValueError):
        screen(atlas)


@pytest.mark.parametrize("key", [5, True, None, ""])
def test_offset_names_must_be_nonempty_strings(key):
    with pytest.raises(ValueError, match="offset names"):
        response(offsets={**OFFSETS, key: 0.0})
    with pytest.raises(ValueError, match="offset names"):
        screen_buoyancy_atlas(
            _atlas({"a": layout(2.0)}), RISER, {**OFFSETS, key: 0.0}, SECTION, 5.0, 50.0,
            ConstraintLimits(1e8, 1.0, 0.0, 10.0, "s"), "s", {})


def test_layout_and_section_types_are_checked():
    with pytest.raises(ValueError, match="BuoyancyLayout"):
        static_excursion_response(layout().to_dict(), RISER, OFFSETS, SECTION, 5.0, 50.0, "s")
    with pytest.raises(ValueError, match="RiserSection"):
        response(section=(0.25, 0.02, 2.07e11))


def test_numpy_integer_shared_inputs_screen_the_atlas():
    riser = {**RISER, "hangoff_angle_deg": np.int64(10), "water_depth_m": np.int32(1500)}
    result = screen_buoyancy_atlas(
        _atlas({"a": layout(2.0)}), riser, {**OFFSETS, "near": np.int16(-50)}, SECTION,
        np.int32(5), np.uint8(50), ConstraintLimits(1e8, 1.0, 0.0, 10.0, "s"), "s",
        {"a": {k: np.int64(30) for k in CLEAR}})
    assert result.candidates[0].rank == 1
    assert result.candidates[0].objective_MPa == _screen({"a": layout(2.0)}).candidates[0].objective_MPa


@pytest.mark.parametrize("column", ["case_id", "net_buoyancy_per_module_N"])
@pytest.mark.parametrize("first", [True, False])
def test_duplicate_atlas_column_refused_before_ranking(column, first):
    atlas = _atlas({"a": layout(2.0), "weak": layout(1.55)})
    other = atlas.grid[[column]].copy()
    if column != "case_id":
        other.loc[0, column] = layout(1.0).net_buoyancy_per_module_N
    atlas.grid = pd.concat([other, atlas.grid] if first else [atlas.grid, other], axis=1)
    with pytest.raises(ValueError, match="duplicate"):
        screen_buoyancy_atlas(
            atlas, RISER, OFFSETS, SECTION, 5.0, 50.0,
            ConstraintLimits(1e8, 1.0, 0.0, 10.0, "s"), "s", {"a": CLEAR, "weak": CLEAR},
        )


def test_touchdown_step_between_stations():
    item = BuoyancyLayout(200, 4.66, 0, 9320, 2031.1)
    offsets = {"near": -2, "far": 2, "cross": {"x_m": 0, "y_m": 2}}
    for step in (5, 0.1):
        result = response(item, offsets=offsets, station_spacing_m=step)
        lo, hi = result.touchdown_interval_m
        stresses = zip(*(e.stress_MPa for e in result.excursions))
        peak = max(max(v) - min(v) for s, v in zip(result.arc_length_m, stresses) if lo <= s <= hi)
        # Crossing touchdown removes E*OD*w/(2H) on the grounded side.
        assert peak == pytest.approx(91.24934, abs=0.001)
