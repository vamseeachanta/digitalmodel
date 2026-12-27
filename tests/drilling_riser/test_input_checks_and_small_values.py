"""Hand values and input checks for the small drilling-riser functions no other test reached."""

from __future__ import annotations

import csv
import json
import math
from pathlib import Path
from types import SimpleNamespace

import pytest
import yaml

from digitalmodel.drilling_riser import generic_campaign, generic_tension, tsj_workflow, workflow
from digitalmodel.drilling_riser.adapter import compute_riser_string_weight_kn, register_riser_components
from digitalmodel.drilling_riser.assembly import check_rig_capability, minimum_top_tension_16q
from digitalmodel.drilling_riser.envelope import resolve_envelope_criteria
from digitalmodel.drilling_riser.global_model import fatigue_channels as fc
from digitalmodel.drilling_riser.global_model import spec as sp
from digitalmodel.drilling_riser.global_model.raos import parse_direction_grouped_rao_text
from digitalmodel.drilling_riser.operability import operability_fraction
from digitalmodel.drilling_riser.postprocess import stress_range as sr
from digitalmodel.drilling_riser.postprocess.aggregate import sha256_file
from digitalmodel.drilling_riser.postprocess.clearance import limiting_angle_deg
from digitalmodel.drilling_riser.riser_response import solve_static_response

from .global_model.conftest import synthetic_spec
from .global_model.fake_orcaflex import OFX, FakeModel, FakeObject
from .global_model.test_nonlinear_vessel_foundation import _foundation

ROOT = Path(__file__).resolve().parents[2]


# ---------------------------------------------------------------- tensions and weights
def test_minimum_top_tension_with_a_failed_unit_and_fleet_angle():
    """API RP 16Q: Tmin = T_SRmin N / [Rf (N - n)] x fleet factor = 1000 x 8 / (0.9 x 7) x 1.02 = 1295.238 kN."""
    kw = dict(n_units=8, n_fail=1, efficiency=0.9)
    assert minimum_top_tension_16q(1000.0, **kw, fleet_angle_factor=1.02) == pytest.approx(1295.2381, rel=1e-7)
    with pytest.raises(ValueError, match="fleet_angle_factor"):
        minimum_top_tension_16q(1000.0, **kw, fleet_angle_factor=0.99)


def test_a_rig_with_no_surviving_tensioner_gets_no_verdict():
    rig = SimpleNamespace(rig_ref="R", n_tensioners=4, n_tensioner_units=4, n_wires=None, tensioner_capacity_kips=200.0, tensioner_capacity_basis="per_unit")
    out = check_rig_capability(1000.0, rig, n_fail=4)
    assert out.verdict == "INSUFFICIENT_DATA" and out.capacity_kn is None and "no surviving" in out.reason


def test_components_are_summed_and_incomplete_ones_reported():
    assert compute_riser_string_weight_kn([{"submerged_weight_kn": 10}, {"submerged_weight_kn": -4.5}]) == 5.5
    with pytest.raises(ValueError, match="J2 lacks submerged_weight_kn"):
        compute_riser_string_weight_kn([{"component_id": "J2"}])
    assert register_riser_components([{}], registry={}) == (0, 1)


@pytest.mark.parametrize("change, message", [({"length_m": 0.0}, "positive"), ({"tension_n": -1.0}, "positive"),
                                             ({"n_nodes": 2}, "n_nodes")])
def test_static_response_rejects_bad_inputs(change, message):
    good = dict(length_m=1000.0, top_offset_m=10.0, tension_n=1e6, ei_nm2=1e8, current_load_n_per_m=0.0, n_nodes=11)
    with pytest.raises(ValueError, match=message):
        solve_static_response(**{**good, **change}, constant_tension=True)


def test_an_unknown_criteria_set_is_rejected():
    with pytest.raises(ValueError, match="criteria_set must be one of"):
        resolve_envelope_criteria(criteria_set="none")


def test_an_empty_scatter_is_refused():
    """No sea state is evidence for nothing: neither 0 nor 1 (F30, #7102)."""
    with pytest.raises(ValueError, match="at least one sea state"):
        operability_fraction([], 3.0)
    assert operability_fraction([1.0, 3.0, 3.1, 5.0], 3.0) == 0.5


def test_clearance_angle_limits():
    """With a point pivot member (d = 0) the angle is atan(D / 2h): D = 2, h = 1 gives 45 deg."""
    assert limiting_angle_deg(1.0, 0.0, 2.0) == pytest.approx(45.0)
    assert limiting_angle_deg(1.0, 2.0, 2.0) == 0.0  # fills the opening when straight
    assert limiting_angle_deg(0.0, 1e-6, 2.0) == pytest.approx(math.degrees(math.acos(5e-7)))  # #6517: no 89.9 cap


# ---------------------------------------------------------------- stress range
def test_stress_range_is_the_largest_over_the_wall_positions():
    """At arc 0 the ranges are 30 (theta 0) and 50 (theta 90); at arc 10 they are 80 and 20 kPa."""
    graphs = {0.0: ([0.0, 10.0], [-10.0, -40.0], [20.0, 40.0]), 90.0: ([0.0, 10.0], [0.0, 0.0], [50.0, 20.0])}

    class Line(FakeObject):
        def RangeGraph(self, name, period, extra=None, arclengthRange=None):
            assert (name, extra["RadialPos"]) == ("ZZ stress", "outer")
            x, lo, hi = graphs[extra["Theta"]]
            return SimpleNamespace(X=x, Min=lo, Max=hi)

    out = sr.extract(FakeModel(Line("Riser")), OFX, thetas=(0, 90))
    assert out["lines"]["Riser"] == {"arc_m": [0.0, 10.0], "zz_range_max": [50.0, 80.0], "theta_deg": [90.0, 0.0]}
    graphs[90.0] = ([0.0], [0.0], [50.0])
    with pytest.raises(ValueError, match="grid changed"):
        sr.extract(FakeModel(Line("Riser")), OFX, thetas=(0, 90))


def test_turning_points_and_the_significant_range_of_a_regular_history():
    """A regular history of amplitude A has every range equal to 2A, so H1/3 = 2A."""
    assert list(sr.turning_points([0, 1, 1, 2, 0, 0, 3])) == [0, 2, 0, 3]
    assert list(sr.turning_points([5.0, 5.0, 5.0])) == [5.0]
    assert sr.significant_range([0.0] + [2.0, -2.0] * 30 + [0.0]) == pytest.approx(4.0)
    assert sr.significant_range(half_cycle_ranges=[]) == 0.0
    with pytest.raises(ValueError, match="one-dimensional"):
        sr.turning_points([[1.0, 2.0], [3.0, 4.0]])
    with pytest.raises(ValueError, match="non-finite"):
        sr.turning_points([0.0, float("nan"), 1.0])


# ---------------------------------------------------------------- fatigue stations
def test_conductor_stations_run_down_from_the_datum():
    """A 20 m conductor: every 5 m below the datum, arc measured from its base."""
    spec = synthetic_spec().model_copy(update={"foundation": _foundation()})
    got = [(arc, label) for line, arc, label in fc.stations(spec) if line == "Conductor"]
    assert [arc for arc, _ in got] == [20.0, 15.0, 10.0, 5.0, 0.0]
    assert got[1][1] == "conductor@5.0m below datum"


def test_fatigue_counting_edge_cases():
    assert fc.half_cycles([1.0]) == []
    for missing in ([], [0, float("nan"), 10]):
        with pytest.raises(ValueError, match="history"):
            fc.peak_to_valley_ok([10], missing)
        with pytest.raises(ValueError, match="history"):
            fc.half_cycles(missing)
    out = fc.half_cycle_histogram([-1.0, 2.0], n_bins=2)
    assert (out["counts"], out["out_of_range"]) == ([0, 1], 1)


# ---------------------------------------------------------------- model input checks
def _curve(**over):
    return {"depth_m": 0.0, "y_m": [0.0, 0.1], "p_n_per_m": [0.0, 100.0], **over}


@pytest.mark.parametrize("make, message", [
    (lambda: sp.tube_section(od_m=0.5, wall_m=0.25, youngs_modulus_pa=1.0), "invalid tube"),
    (lambda: sp.FlexJoint(pivot_z_m=0, rotational_stiffness_nm_per_rad=1, moment_rotation_deg_nm=[(1, 1), (2, 2)]),
     "start at"),
    (lambda: sp.CurrentProfile(depth_speed_m_s=[(0, 1), (10, -1)]), "speeds must be >= 0"),
    (lambda: sp.CurrentProfile(depth_speed_m_s=[(10, 1), (5, 1)]), "strictly increasing"),
    (lambda: sp.CurrentProfile(depth_speed_m_s=[(0, 0), (5, 0)]), "no non-zero"),
    (lambda: sp.PYCurve(**_curve(y_m=[0.0, 0.1, 0.2])), "same length"),
    (lambda: sp.PYCurve(**_curve(p_n_per_m=[1.0, 2.0])), "start at"),
    (lambda: sp.PYCurve(**_curve(y_m=[0.0, 0.0])), "strictly increasing"),
    (lambda: sp.PYCurve(**_curve(y_m=[0.0, 0.1, 0.2], p_n_per_m=[0.0, 5.0, 4.0])), "must not decrease"),
    (lambda: sp.HangOff(mode="soft"), "spring_tension_n"),
    (lambda: sp.VesselTrajectory(t_s=[0, 1], x_m=[0, 1], y_m=[0, 1, 2]), "same length"),
    (lambda: sp.VesselTrajectory(t_s=[1, 2], x_m=[0, 1], y_m=[0, 1]), "start at 0"),
])
def test_model_inputs_that_cannot_be_right_are_rejected(make, message):
    with pytest.raises(ValueError, match=message):
        make()


def _raos(**over):
    six = [[0.0] * 6, [0.0] * 6]
    return {"phase_convention": "leads", "directions_deg": [0.0], "frequencies_rad_s": [0.5, 1.0],
            "amplitude": [six], "phase_deg": [six], **over}


@pytest.mark.parametrize("change, message", [({"directions_deg": [90.0, 0.0]}, "directions"),
                                             ({"frequencies_rad_s": [1.0, 0.5]}, "frequencies"),
                                             ({"phase_deg": [[[0.0] * 5] * 2]}, "phase_deg must be")])
def test_rao_tables_must_be_complete_and_ordered(change, message):
    sp.DisplacementRAOs(**_raos())
    with pytest.raises(ValueError, match=message):
        sp.DisplacementRAOs(**_raos(**change))


@pytest.mark.parametrize("change, message", [
    (lambda d: d["stack"][0].update(name="Slick joint"), "unique"),
    (lambda d: d.update(wellhead_datum_z_m=d["wellhead_datum_z_m"] - 1.0), "wellhead datum"),
    (lambda d: d["environment"].update(water_depth_m=100.0), "below the seabed"),
    (lambda d: d["tensioners"].update(sheave_z_m=0.0), "above the tension ring"),
])
def test_riser_geometry_must_close(change, message):
    d = synthetic_spec().model_dump()
    change(d)
    with pytest.raises(ValueError, match=message):
        sp.RiserGlobalModelSpec.model_validate(d)


def test_rao_text_blocks_are_checked():
    row = "{d} {f} " + " ".join(["1 10"] * 6)
    block = "RAO for direction {d} deg\n" + row.replace("{f}", "0.5") + "\n" + row.replace("{f}", "1.0") + "\n"
    out = parse_direction_grouped_rao_text(block.replace("{d}", "90") + block.replace("{d}", "0"))
    assert out["directions_deg"] == [0.0, 90.0] and out["frequencies_rad_s"] == [0.5, 1.0]
    assert out["amplitude"][0][0] == [1.0] * 6 and out["phase_deg"][1][1] == [10.0] * 6
    zero = block.replace("{d}", "0")
    for text, message in ((zero + zero, "appears twice"), ("no blocks", "no RAO direction"),
                          (zero.replace("\n0 0.5", "\n45 0.5"), "row heading"),
                          (zero + block.replace("{d}", "90").replace(" 1.0 ", " 2.0 "), "frequency grid")):
        with pytest.raises(ValueError, match=message):
            parse_direction_grouped_rao_text(text)


# ---------------------------------------------------------------- workflow inputs
def test_depth_grid_is_evenly_spaced():
    assert workflow._depth_factors({"depth_grid": {"start": 0, "stop": 1, "num": 5}}) == [0.0, 0.25, 0.5, 0.75, 1.0]


@pytest.mark.parametrize("settings, message", [
    ({}, "list or mapping"), ({"depth_factors": []}, "not be empty"), ({"depth_factors": [0.0, 1.5]}, "between 0 and 1"),
    ({"depth_factors": [0.5, 0.5]}, "strictly increasing"), ({"depth_grid": {"start": 0, "stop": 1, "num": 1}}, "at least 2")])
def test_bad_depth_factors_are_rejected(settings, message):
    with pytest.raises(ValueError, match=message):
        workflow._depth_factors(settings)


def test_partial_slip_ring_inputs_name_what_is_missing():
    assert workflow._optional_slip_ring_tension({}, 1000.0) is None
    with pytest.raises(ValueError, match="mud_column_m"):
        workflow._optional_slip_ring_tension({"internal_area_m2": 0.1}, 1000.0)


TAPER = [{"position_m": 0.0, "OD_mm": 500.0, "WT_mm": 30.0}]


def test_stress_joint_inputs_in_either_unit():
    assert tsj_workflow._effective_tension_n({"effective_tension_kN": 2.5}) == 2500.0
    assert tsj_workflow._pressure_pa({"p_mpa": 12}, ("p_pa",), ("p_mpa",), 0.0) == 12.0e6
    assert tsj_workflow._pressure_pa({}, ("p_pa",), ("p_mpa",), 5.0) == 5.0
    assert tsj_workflow._sections({"taper": TAPER}) == TAPER


@pytest.mark.parametrize("call, message", [
    (lambda: tsj_workflow._effective_tension_n({}), "is required"),
    (lambda: tsj_workflow._effective_tension_n({"effective_tension_N": 0}), "must be positive"),
    (lambda: tsj_workflow._pressure_pa({"p_pa": -1}, ("p_pa",), ("p_mpa",), 0.0), "non-negative"),
    (lambda: tsj_workflow._sections({"taper": []}), "non-empty"),
    (lambda: tsj_workflow._sections({"taper": [1]}), "mappings"),
    (lambda: tsj_workflow._sections({"taper": TAPER * 2}), "strictly increasing"),
    (lambda: tsj_workflow._sections({"taper": [{**TAPER[0], "WT_mm": 250.0}]}), "no bore"),
    (lambda: tsj_workflow._sections({"taper": [{**TAPER[0], "WT_mm": 0.0}]}), "must be positive"),
    (lambda: tsj_workflow._sections({"taper": [{**TAPER[0], "position_m": -1.0}]}), "non-negative"),
    (lambda: tsj_workflow._sections({"taper": [{"OD_mm": 500.0, "WT_mm": 30.0}]}), "position_m is required"),
])
def test_bad_stress_joint_inputs_are_rejected(call, message):
    with pytest.raises(ValueError, match=message):
        call()


def test_output_names_fall_back_to_the_working_directory(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    for module, stem in ((workflow, "riser_stackup"), (tsj_workflow, "tsj_sizing")):
        assert module._config_dir({}) == tmp_path and module._input_stem({}) == stem
        assert module._config_dir({"_config_file_path": "a/b/case.yml"}) == Path("a/b")
        assert module._input_stem({"_config_file_path": "a/b/case.yml"}) == "case"


# ---------------------------------------------------------------- generic campaign
def test_tensioner_counts_and_weight_factor():
    """One of six failed: 5/6 survive; fwt 1.05 keeps 5 % of the weight in reserve."""
    assert generic_tension.surviving_share(basis={"n_units": 6, "n_fail": 1}) == pytest.approx(5.0 / 6.0)
    assert generic_tension.weight_reserve(basis={"fwt": 1.05}) == pytest.approx(0.05)
    with pytest.raises(ValueError, match="integers"):
        generic_tension.surviving_share(basis={"n_units": 6.0, "n_fail": 1})
    for fwt in (0.99, float("nan"), True):
        with pytest.raises(ValueError, match="at least one"):
            generic_tension.weight_reserve(basis={"fwt": fwt})


def _one_pipe(**over):
    """A 110 m steel pipe, 0.5 m OD and 0.4 m ID, from a ring at +10 m to a flex joint at -100 m."""
    given = {"ring_z": 10.0, "length": 110.0, "density": 1.2, "attitude": [0, 0, 0], "lower_end": "Flex Joint", **over}
    return {"environment": {"water": {"density": 1.025}}, "generic": {
        "buoys_6d": [{"name": "Tensioner Ring", "initial_position": [0, 0, given["ring_z"]],
                      "properties": {"InitialAttitude": given["attitude"]}},
                     {"name": "Flex Joint", "initial_position": [0, 0, -100.0], "properties": {}}],
        "line_types": [{"name": "Pipe", "outer_diameter": 0.5, "inner_diameter": 0.4,
                        "properties": {"MaterialDensity": 7.85, "Cdn": 1.2, "E": 207.0e6}}],
        "lines": [{"name": "Riser", "properties": {
            "Sections": [{"LineType": "Pipe", "Length": given["length"]}], "ContentsDensity": given["density"],
            "Connection, ConnectionX, ConnectionY, ConnectionZ": [["Tensioner Ring", 0, 0, 0], [given["lower_end"], 0, 0, 0]]}}]}}


def test_member_weight_head_and_stiffness_by_hand():
    """Steel area pi/4 (0.25 - 0.16) = 0.07068583 m2; 100 m of the 110 m is wet, g = 9.81:
    Ws = 9.81 x 0.07068583 (7.85 x 110 - 1.025 x 100) = 527.700 kN
    head = 9.81 x 0.12566371 (1.2 x 110 - 1.025 x 100) = 36.3665 kN; EA = 207e6 x 0.07068583 = 14.63197e6 kN."""
    part = generic_tension.member_basis(_one_pipe(), "Riser")
    assert part["wet_section_lengths_m"] == [pytest.approx(100.0)]
    assert part["ws_kn"] == pytest.approx(527.700, rel=1e-5) and part["head_kn"] == pytest.approx(36.3665, rel=1e-5)
    assert part["ea_kn"] == pytest.approx(14.63197e6, rel=1e-6)
    assert (part["hm_m"], part["hw_m"]) == (110.0, 100.0)
    assert part["cd_d_wet_integral_m2"] == pytest.approx(1.2 * 0.5 * 100.0)


@pytest.mark.parametrize("change, message", [
    ({"ring_z": -5.0}, "ring at/above sea level"), ({"attitude": [0, 5, 0]}, "unrotated"), ({"length": 0.0}, "positive"),
    ({"density": -1.0}, "ContentsDensity"), ({"lower_end": "Tensioner Ring"}, "ring-to-flex-joint")])
def test_member_basis_rejects_what_the_hand_model_cannot_cover(change, message):
    with pytest.raises(ValueError, match=message):
        generic_tension.member_basis(_one_pipe(**change), "Riser")


def test_prepare_writes_the_case_table_forms_and_screen(tmp_path, monkeypatch):
    built = []
    monkeypatch.setattr(generic_campaign, "build_models", lambda root, folder, table: built.append(folder))
    (tmp_path / "preparation.json").write_text(json.dumps({"keep": 1}), encoding="utf-8")
    generic_campaign.prepare(ROOT, tmp_path)
    table = generic_campaign.case_table(ROOT)
    assert built == [tmp_path / "models"]
    assert yaml.safe_load((tmp_path / "case-table.yml").read_text(encoding="utf-8")) == table
    form = json.loads((tmp_path / "criteria-form.json").read_text(encoding="utf-8"))
    assert form and all(item["value"] is None and item["unit"] for item in form.values())
    note = json.loads((tmp_path / "preparation.json").read_text(encoding="utf-8"))
    assert note["keep"] == 1 and note["tension_basis"] == table["tension_basis"]
    with (tmp_path / "screens/column-screen.csv").open(encoding="utf-8", newline="") as stream:
        rows = list(csv.DictReader(stream))
    assert [r["case_id"] for r in rows] == [c["id"] for c in table["cases"]]
    basis = json.loads((tmp_path / "screens/basis.json").read_text(encoding="utf-8"))
    assert basis["screen_csv_sha256"] == generic_campaign.digest(tmp_path / "screens/column-screen.csv")
    assert basis["case_table_sha256"] == generic_campaign.digest(tmp_path / "case-table.yml")


def test_file_digest(tmp_path):
    """FIPS 180-2, example B.1: SHA-256 of 'abc'."""
    path = tmp_path / "a.bin"
    path.write_bytes(b"abc")
    assert sha256_file(path) == "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
