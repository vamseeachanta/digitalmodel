"""Run the naval-architecture engines against closed-form hydrostatics vectors (#161).

The vectors in ``tests/fixtures/test_vectors/naval_architecture/closed_form_hydrostatics.yaml``
are V-section prism hydrostatics upright and heeled (exact triangle geometry), the wall-sided
formula applied to box-barge trim and to the liquid in a rectangular tank, coefficients of
form, the free-surface correction and weight-moment, list and GZ corrections. They were
evaluated at chosen inputs with Python ``math`` from textbook relations, not taken from
digitalmodel, so each assertion compares the engine with an outside formula (comparator
class: closed-form).
"""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.naval_architecture import heeled_hydrostatics as hh
from digitalmodel.naval_architecture import hull_form, hydrostatics, stability
from digitalmodel.naval_architecture import tank_capacity as tc
from digitalmodel.naval_architecture.compartment_flooding import box_body
from digitalmodel.naval_architecture.hull_fixtures import box_mesh
from digitalmodel.naval_architecture.mesh_validation import TriMesh

FIXTURE = (Path(__file__).resolve().parents[1]
           / "fixtures/test_vectors/naval_architecture/closed_form_hydrostatics.yaml")
DATA = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
VECTORS = {v["id"]: v for v in DATA["worked_examples"]}
AXES = ("forward", "port", "up")


def _close(actual: float, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    absolute = (vector.get("absolute_tolerance") or {}).get(key)
    assert vector["tolerance_kind"] == "relative"
    if absolute is not None:
        ok = math.isclose(actual, expected, rel_tol=0.0, abs_tol=absolute)
    else:
        ok = math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0)
    assert ok, f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}"


def _vprism(length: float, depth: float, half_breadth: float) -> TriMesh:
    """Closed outward V-section prism: keel line on y = z = 0, deck at z = depth, x in [0, L]."""
    v = np.array([[0.0, 0.0, 0.0], [0.0, half_breadth, depth], [0.0, -half_breadth, depth],
                  [length, 0.0, 0.0], [length, half_breadth, depth],
                  [length, -half_breadth, depth]])
    f = np.array([[0, 2, 1], [3, 4, 5],            # aft and forward ends
                  [0, 1, 4], [0, 4, 3],            # port side
                  [0, 3, 5], [0, 5, 2],            # starboard side
                  [1, 2, 5], [1, 5, 4]])           # deck
    return TriMesh(v, f, units="m", axes=AXES)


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


@pytest.mark.parametrize("vid", ["vprism_upright_1", "vprism_upright_2"])
def test_upright_row_matches_triangle_section(vid):
    v = VECTORS[vid]
    i = v["inputs"]
    mesh = _vprism(i["length"], i["depth"], i["deck_half_breadth"])
    (row,) = hh.upright_hydrostatics(mesh, [i["draft"]], rho_t_m3=i["density"])
    _close(row.displacement_t, v, "displacement")
    _close(row.km_m, v, "km")
    _close(row.lcb_m, v, "lcb")
    _close(row.lcf_m, v, "lcf")
    _close(row.mct_t_m_per_cm, v, "mct")
    _close(row.tpc_t_per_cm, v, "tpc")
    o = v["outputs"]
    # Second route inside the vector: KM is KB + BM_T, and MCT carries BM_L = L^2 / (6 T).
    assert math.isclose(o["km"], o["kb"] + o["bm_t"], rel_tol=1e-15)
    assert math.isclose(o["mct"], o["displacement"] * o["bm_l"] / (100.0 * i["length"]),
                        rel_tol=1e-15)


@pytest.mark.parametrize("vid", ["vprism_heel_kn_1", "vprism_heel_kn_2"])
def test_heeled_kn_matches_exact_triangle(vid):
    v = VECTORS[vid]
    i = v["inputs"]
    mesh = _vprism(i["length"], i["depth"], i["deck_half_breadth"])
    fp = hh.float_at(mesh, i["displacement"], i["heel"], lcg_m=i["lcg"], rho_t_m3=i["density"])
    _close(fp.kn_m, v, "kn")
    _close(fp.plane_offset_m, v, "plane_offset")
    _close(fp.volume_m3, v, "volume")
    _close(float(fp.buoyancy_centre[1]), v, "buoyancy_y")
    _close(float(fp.buoyancy_centre[2]), v, "buoyancy_z")
    _close(fp.trim_angle_deg, v, "trim_angle")
    o = v["outputs"]
    # The deck edge stays dry, so the triangle reference is the whole immersed section.
    assert o["starboard_side_immersion"] < i["depth"]
    # Second route: KN from the centroid components with the module's e_t = (0, -cos, sin).
    phi = math.radians(i["heel"])
    kn = -o["buoyancy_y"] * math.cos(phi) + o["buoyancy_z"] * math.sin(phi)
    assert math.isclose(kn, o["kn"], rel_tol=1e-14)


def test_box_free_trim_matches_longitudinal_wall_sided_formula():
    v = VECTORS["box_free_trim_wall_sided_1"]
    i = v["inputs"]
    mesh = TriMesh(*box_mesh(i["length"], i["beam"], i["depth"]), units="m", axes=AXES)
    o = v["outputs"]
    fp = hh.float_at(mesh, o["displacement"], 0.0, lcg_m=o["lcg"], rho_t_m3=i["density"])
    _close(fp.trim_angle_deg, v, "trim_angle")
    _close(fp.lcb_m, v, "lcb")
    _close(float(fp.buoyancy_centre[2]), v, "buoyancy_z")
    _close(fp.trim_by_stern_m, v, "trim_by_stern")
    _close(fp.draft_at_midship_m, v, "draft_at_midship")
    # The ends stay within bottom and deck, the validity limit of the wall-sided relation.
    tan_t = math.tan(math.radians(i["trim_by_head"]))
    assert 0.5 * i["length"] * tan_t < min(i["level_draft"], i["depth"] - i["level_draft"])


def _tank(i: dict):
    half_l, half_b = i["length"] / 2.0, i["breadth"] / 2.0
    return box_body((i["centre_x"] - half_l, i["centre_x"] + half_l), (-half_b, half_b),
                    (i["bottom_z"], i["bottom_z"] + i["height"]))


def test_level_tank_row_matches_prism_and_rectangle_inertia():
    v = VECTORS["tank_level_rectangular_1"]
    i = v["inputs"]
    (row,) = tc.capacity_table(_tank(i), [i["sounding"]]).rows
    _close(row.volume_m3, v, "volume")
    _close(row.vcg_m, v, "vcg")
    _close(row.lcg_m, v, "lcg")
    _close(row.tcg_m, v, "tcg")
    _close(row.ullage_m, v, "ullage")
    _close(row.i_t_m4, v, "i_t")
    _close(row.i_l_m4, v, "i_l")
    _close(row.fsm_t_m(i["density"]), v, "fsm")


def test_heeled_tank_moment_matches_wall_sided_liquid():
    v = VECTORS["tank_heel_wall_sided_1"]
    i = v["inputs"]
    level = VECTORS["tank_level_rectangular_1"]["inputs"]
    fs = tc.free_surface_moment_at_heel(_tank(level), i["volume"], i["heel"],
                                        density_t_m3=i["density"])
    _close(fs.shift_m, v, "shift")
    _close(fs.moment_t_m, v, "moment")
    _close(fs.effective_fsm_t_m, v, "effective_fsm")
    _close(fs.i_t_m4, v, "i_t_heeled")


def test_form_coefficients_of_a_v_section_prism():
    v = VECTORS["hull_coefficients_vprism_1"]
    i = v["inputs"]
    cb = hull_form.block_coefficient(i["volume"], i["length"], i["beam"], i["draft"])
    cm = hull_form.midship_coefficient(i["midship_area"], i["beam"], i["draft"])
    cwp = hull_form.waterplane_coefficient(i["waterplane_area"], i["length"], i["beam"])
    _close(cb, v, "cb")
    _close(cm, v, "cm")
    _close(cwp, v, "cwp")
    _close(hull_form.prismatic_coefficient(cb, cm), v, "cp")
    _close(hull_form.vertical_prismatic_coefficient(cb, cwp), v, "cvp")
    _close(hull_form.volumetric_coefficient(i["volume"], i["length"]), v, "volumetric")
    _close(hull_form.displacement_from_cb(cb, i["length"], i["beam"], i["draft"],
                                          rho=i["density"]), v, "displacement")
    # The prism of vprism_upright_1 is the same body: its mesh volume closes the loop.
    upright = VECTORS["vprism_upright_1"]["outputs"]
    assert math.isclose(upright["displacement"], v["outputs"]["displacement"], rel_tol=1e-15)


def test_free_surface_correction_matches_rho_g_i_over_w():
    v = VECTORS["free_surface_correction_customary_1"]
    i = v["inputs"]
    fsc, gm_eff = stability.free_surface_correction(
        i["displacement"], i["kg"], i["km"], i["tank_length"], i["tank_breadth"],
        i["fluid_density"])
    _close(fsc, v, "fsc")
    _close(gm_eff, v, "gm_effective")
    o = v["outputs"]
    # The engine keeps the EN400 g = 32.17 ft/s^2; standard gravity raises FSC by 1.26e-4.
    assert stability.G == i["gravity"]
    assert fsc / o["fsc_exact_g"] - 1.0 == pytest.approx(-1.2583e-4, abs=1e-8)


def test_weight_moments_list_and_gz_correction():
    v = VECTORS["weight_moments_list_gz_1"]
    i = v["inputs"]
    kg1 = hydrostatics.vertical_cg_after_weight_change(i["displacement"], i["kg"],
                                                       i["added_weight"], i["added_kg"])
    _close(kg1, v, "kg_new")
    w1 = v["outputs"]["displacement_new"]
    assert w1 == i["displacement"] + i["added_weight"]
    tcg = hydrostatics.transverse_cg_after_weight_shift(w1, 0.0, i["shifted_weight"],
                                                        i["shift_distance"],
                                                        direction="starboard")
    _close(tcg, v, "tcg_new")
    _close(stability.list_angle_deg(tcg, i["gm"]), v, "list_angle")
    _close(stability.gz_after_cg_shift(i["heel"], i["gz"], kg1 - i["kg"], tcg), v,
           "gz_corrected")
