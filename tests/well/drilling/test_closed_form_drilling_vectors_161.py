"""Run the rig-site calculators against closed-form drilling vectors (#161).

The vectors in ``tests/fixtures/test_vectors/drilling/closed_form_drilling.yaml`` are pump
swept volume, cylinder and annulus capacities, sectioned circulating volumes and transit
times, hydrostatic pressure and ECD in field and SI units, constant-curvature slide arcs and
the spherical-triangle dogleg and toolface. They were evaluated at chosen inputs with Python
``math`` from exact unit definitions and circle geometry, not taken from digitalmodel, so each
assertion compares the engine with an outside formula (comparator class: closed-form).
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.well.drilling import rig_calcs as rc

FIXTURE = (Path(__file__).resolve().parents[2]
           / "fixtures/test_vectors/drilling/closed_form_drilling.yaml")
DATA = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
VECTORS = {v["id"]: v for v in DATA["worked_examples"]}


def _close(actual: float, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    absolute = (vector.get("absolute_tolerance") or {}).get(key)
    assert vector["tolerance_kind"] == "relative"
    if absolute is not None:
        ok = math.isclose(actual, expected, rel_tol=0.0, abs_tol=absolute)
    else:
        ok = math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0)
    assert ok, f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}"


def test_fixture_holds_ten_traceable_records():
    assert DATA["source_type"] == "literature"
    assert len(DATA["worked_examples"]) == 10
    assert len(VECTORS) == 10
    for v in VECTORS.values():
        assert v["use_as_test"] is True
        for field in ("source", "source_version", "source_section", "formula", "inputs",
                      "input_units", "outputs", "output_units", "tolerance", "tolerance_basis"):
            assert v.get(field), f"{v['id']} lacks {field}"
        assert set(v["outputs"]) == set(v["output_units"]), v["id"]
        assert set(v["inputs"]) == set(v["input_units"]), v["id"]


@pytest.mark.parametrize("vid,kind", [("pump_geometry_triplex_1", "triplex"),
                                      ("pump_geometry_duplex_1", "duplex")])
def test_pump_output_matches_swept_volume(vid, kind):
    v = VECTORS[vid]
    i = v["inputs"]
    result = rc.pump_output(i["liner"], i["stroke"], i["efficiency"], i["spm"], kind=kind,
                            rod_diameter=i.get("rod_diameter"))
    _close(result.volume_per_stroke, v, "volume_per_stroke")
    _close(result.flow_rate, v, "flow_rate")


def test_field_capacities_match_cylinder_volumes():
    v = VECTORS["cylinder_capacity_field_1"]
    i = v["inputs"]
    _close(rc.pipe_capacity(i["pipe_id"]), v, "pipe_capacity")
    _close(rc.annular_capacity(i["hole_diameter"], i["pipe_od"]), v, "annular_capacity")
    _close(rc.pipe_displacement(i["pipe_od"], i["pipe_id"]), v, "open_end_displacement")
    _close(rc.pipe_displacement(i["pipe_od"], i["pipe_id"], closed_end=True), v,
           "closed_end_displacement")
    # The familiar field divisor: capacity = d^2 / 1029.4 bbl/ft.
    _close(i["pipe_id"] ** 2 / rc.pipe_capacity(i["pipe_id"]), v, "divisor_1029")
    assert round(v["outputs"]["divisor_1029"], 1) == 1029.4


def test_si_capacities_with_washout_match_cylinder_volumes():
    v = VECTORS["cylinder_capacity_si_washout_1"]
    i = v["inputs"]
    w = i["washout_factor"]
    _close(rc.open_hole_capacity(i["hole_diameter"], washout_factor=w, units="si"), v,
           "open_hole_capacity")
    _close(rc.annular_capacity(i["hole_diameter"], i["pipe_od"], washout_factor=w, units="si"), v,
           "annular_capacity")
    _close(rc.pipe_capacity(i["pipe_id"], units="si"), v, "pipe_capacity")


def test_system_volumes_and_circulation_times_match_section_sums():
    v = VECTORS["circulation_two_section_field_1"]
    i = v["inputs"]
    sections = [rc.Section(length, hole, od, bore) for length, hole, od, bore in
                zip(i["lengths"], i["hole_diameters"], i["pipe_ods"], i["pipe_ids"], strict=True)]
    vols = rc.system_volumes(sections, surface_volume=i["surface_volume"])
    _close(vols.pipe, v, "pipe_volume")
    _close(vols.annulus, v, "annular_volume")
    _close(vols.open_end, v, "open_end_displacement")
    _close(vols.closed_end, v, "closed_end_displacement")
    _close(vols.hole, v, "hole_volume")
    _close(vols.total, v, "total_volume")
    times = rc.circulation_times(vols.pipe, vols.annulus, i["volume_per_stroke"], i["spm"],
                                 return_line_volume=i["return_line_volume"])
    for name, transit in (("surface_to_bit", times.surface_to_bit),
                          ("bottoms_up", times.bottoms_up), ("lag", times.lag)):
        _close(transit.strokes, v, f"{name}_strokes")
        _close(transit.minutes, v, f"{name}_minutes")


def test_field_hydrostatics_match_bourgoyne_relations():
    v = VECTORS["hydrostatic_field_1"]
    i = v["inputs"]
    _close(rc.pressure_gradient(i["mud_weight"]), v, "pressure_gradient")
    _close(rc.hydrostatic_pressure(i["mud_weight"], i["tvd"]), v, "hydrostatic_pressure")
    _close(rc.equivalent_mud_weight(i["pressure"], i["tvd"]), v, "equivalent_mud_weight")
    _close(rc.ecd(i["mud_weight"], i["tvd"], i["annular_pressure_loss"]), v, "ecd")
    # The rounded 0.052 differs from the exact 12/231 by 0.1 %; the engine keeps the rounding.
    exact = v["outputs"]["exact_field_factor"]
    assert math.isclose(exact, 12.0 / 231.0, rel_tol=1e-15)
    assert rc.pressure_gradient(1.0) == pytest.approx(0.052, rel=1e-15)
    assert rc.pressure_gradient(1.0) / exact - 1.0 == pytest.approx(0.001, abs=1e-6)


def test_si_hydrostatics_match_rho_g_h():
    v = VECTORS["hydrostatic_si_1"]
    i = v["inputs"]
    _close(rc.pressure_gradient(i["mud_weight"], units="si"), v, "pressure_gradient")
    _close(rc.hydrostatic_pressure(i["mud_weight"], i["tvd"], units="si"), v,
           "hydrostatic_pressure")
    _close(rc.ecd(i["mud_weight"], i["tvd"], i["annular_pressure_loss"], units="si"), v, "ecd")


@pytest.mark.parametrize("vid", ["slide_circular_arc_build_1", "slide_circular_arc_turn_1"])
def test_project_slide_matches_circle_geometry(vid):
    v = VECTORS[vid]
    i = v["inputs"]
    start = rc.SurveyStation(md=i["start_md"], inclination_deg=i["start_inclination_deg"],
                             azimuth_deg=i["start_azimuth_deg"], tvd=i.get("start_tvd", 0.0))
    end = rc.project_slide(start, i["motor_yield"], i["toolface_deg"], i["slide_length"])
    for key in ("md", "inclination_deg", "azimuth_deg", "tvd", "north", "east"):
        _close(getattr(end, key), v, key)


def test_build_arc_vector_is_a_circle_without_engine():
    """Second route: the end point lies on the circle of radius R centred R north of the start."""
    o = VECTORS["slide_circular_arc_build_1"]["outputs"]
    radius = o["radius"]
    assert math.isclose(math.hypot(o["tvd"], o["north"] - radius), radius, rel_tol=1e-12)
    assert round(radius, 1) == 1909.9  # 5729.58 / 3 deg per 100 ft


def test_inverse_slide_matches_spherical_triangle():
    v = VECTORS["inverse_slide_spherical_1"]
    i = v["inputs"]
    start = rc.SurveyStation(md=0.0, inclination_deg=i["start_inclination_deg"],
                             azimuth_deg=i["start_azimuth_deg"])
    plan = rc.inverse_slide(start, i["target_inclination_deg"], i["target_azimuth_deg"],
                            i["motor_yield"])
    _close(plan.length, v, "length")
    _close(plan.toolface_deg, v, "toolface_deg")
    _close(plan.length * i["motor_yield"] / 100.0, v, "dogleg_deg")
    # Round trip: projecting the plan reaches the target direction.
    end = rc.project_slide(start, i["motor_yield"], plan.toolface_deg, plan.length)
    assert end.inclination_deg == pytest.approx(i["target_inclination_deg"], abs=1e-9)
    assert end.azimuth_deg == pytest.approx(i["target_azimuth_deg"], abs=1e-9)
