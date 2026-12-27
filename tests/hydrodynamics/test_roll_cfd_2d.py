"""Tests for the 2-D forced-roll CFD case writer and post-processing."""

from __future__ import annotations

import importlib.util
import json
import math
from collections import Counter
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics import roll_cfd_2d as rc
from digitalmodel.hydrodynamics import roll_damping_hull_library as lib


@pytest.fixture(scope="module")
def box():
    return rc.RollSectionCase()


def _edges(tris):
    edges = Counter()
    for t in tris:
        for i in range(3):
            a = tuple(np.round(t[i], 12))
            b = tuple(np.round(t[(i + 1) % 3], 12))
            edges[tuple(sorted((a, b)))] += 1
    return edges


@pytest.mark.parametrize("shape,keels", [("box", False), ("rounded", False), ("box", True), ("rounded", True)])
def test_stl_closed_and_outward(shape, keels):
    case = rc.RollSectionCase(shape=shape, keels=keels)
    tris = rc.stl_triangles(case)
    assert all(n == 2 for n in _edges(tris).values())
    vol = sum(np.dot(t[0], np.cross(t[1], t[2])) for t in tris) / 6.0
    area = abs(rc._signed_area(rc.section_polygon(case)))
    assert vol == pytest.approx(area * 3.0 * case.background_cell, rel=1e-9)
    assert vol > 0.0  # outward normals


@pytest.mark.parametrize("shape", ["box", "rounded"])
def test_keel_plates_on_bisector(shape):
    case = rc.RollSectionCase(shape=shape, keels=True)
    poly = rc.section_polygon(case)
    s = 1.0 / case.scale
    b2, d = case.beam / 2 * s, case.draft * s
    if shape == "box":
        root = np.array([b2, -d])
    else:
        c = case.corner * s
        root = np.array([b2 - c, -d + c]) + c * np.array([1, -1]) / math.sqrt(2)
    u = np.array([1.0, -1.0]) / math.sqrt(2)
    tip = root + case.keel_depth * s * u
    # the two starboard tip corners sit half a thickness either side of the bisector
    rel = poly - tip
    dist = np.hypot(rel[:, 0], rel[:, 1])
    near = poly[dist < case.keel_thickness * s]
    assert len(near) == 2
    perp = np.array([1.0, 1.0]) / math.sqrt(2)
    offs = sorted(float(np.dot(p - root, perp)) for p in near)
    assert offs == pytest.approx([-0.5 * case.keel_thickness * s, 0.5 * case.keel_thickness * s], abs=1e-12)
    along = [float(np.dot(p - root, u)) for p in near]
    assert along == pytest.approx([case.keel_depth * s] * 2, abs=1e-12)
    # port keel mirrors starboard
    mirrored = np.column_stack([-poly[:, 0], poly[:, 1]])
    for p in near:
        assert np.min(np.hypot(*(mirrored - p).T)) < 1e-12


def test_froude_scaling(box):
    assert box.full_period == pytest.approx(rc.r2_box_natural_period(10.0))
    assert 8.3 < box.full_period < 8.6
    assert box.model_period == pytest.approx(box.full_period / math.sqrt(50.0))
    assert box.m(box.beam) == pytest.approx(0.6)
    assert box.roll_axis_height == pytest.approx(0.04)
    medium = rc.RollSectionCase(mesh="medium")
    assert medium.cell(medium.levels["hull_surface"]) == pytest.approx(0.5 * box.cell(box.levels["hull_surface"]))


def test_tank_meets_reflection_rule(box):
    half = box.tank_half_length - box.m(box.beam) / 2
    # a wave leaving at t = 0 at the group velocity cannot be back before the end
    assert 2.0 * half / box.group_velocity > box.end_time
    assert box.water_depth >= 0.5 * box.wavelength


def test_case_files(tmp_path):
    case = rc.RollSectionCase(keels=True)
    d = rc.write_case(case, tmp_path)
    for rel in (
        "Allrun", "mesh3d/system/blockMeshDict", "mesh3d/system/snappyHexMeshDict",
        "mesh3d/constant/triSurface/hull.stl", "system/extrudeMeshDict", "system/controlDict",
        "constant/dynamicMeshDict", "0.orig/pointDisplacement", "0.orig/U", "0.orig/p_rgh",
        "0.orig/alpha.water", "0.orig/cellDisplacement", "case.json",
    ):
        assert (d / rel).is_file(), rel
    dyn = (d / "constant/dynamicMeshDict").read_text(encoding="utf-8")
    assert "dynamicMotionSolverFvMesh" in dyn and "displacementLaplacian" in dyn
    assert "quadratic inverseDistance (hull)" in dyn
    pd = (d / "0.orig/pointDisplacement").read_text(encoding="utf-8")
    assert "solidBodyMotionDisplacement" in pd and "oscillatingRotatingMotion" in pd
    assert f"{case.omega:.9g}" in pd and "(10 0 0)" in pd and "(0 0 0.04)" in pd
    cd = (d / "system/controlDict").read_text(encoding="utf-8")
    assert "type            forces;" in cd and "patches         (hull);" in cd
    assert "purgeWrite      4;" in cd and "interFoam" in cd
    ex = (d / "system/extrudeMeshDict").read_text(encoding="utf-8")
    assert "sourcePatches   (front);" in ex and "exposedPatchName back;" in ex
    sn = (d / "mesh3d/system/snappyHexMeshDict").read_text(encoding="utf-8")
    assert "keelZone1" in sn and "keelZone2" in sn
    al = (d / "Allrun").read_text(encoding="utf-8")
    assert "timeout" in al and "rm -rf processor*" in al and "exit 3" in al
    assert (d / "Allrun").stat().st_mode & 0o100
    assert (d / "constant/turbulenceProperties").read_text(encoding="utf-8").count("laminar") == 1


def test_sst_option_writes_turbulence_fields(tmp_path):
    d = rc.write_case(rc.RollSectionCase(turbulence="kOmegaSST"), tmp_path)
    assert "kOmegaSST" in (d / "constant/turbulenceProperties").read_text(encoding="utf-8")
    for f in ("k", "omega", "nut"):
        assert (d / "0.orig" / f).is_file()
    assert "omegaWallFunction" in (d / "0.orig/omega").read_text(encoding="utf-8")


def test_no_dashes_in_generated_text(tmp_path):
    d = rc.write_case(rc.RollSectionCase(keels=True), tmp_path)
    for p in d.rglob("*"):
        if p.is_file() and p.suffix != ".stl":
            assert "\u2013" not in p.read_text(encoding="utf-8") and "\u2014" not in p.read_text(encoding="utf-8")


def _synthetic(case, b44_per_m, n_per_period=200):
    t = np.linspace(0.0, case.end_time, case.periods_simulated * n_per_period + 1)
    phi = rc.imposed_roll(case, t)
    w = case.omega
    dphi = case.amplitude * w * np.cos(w * t)
    ddphi = -w * w * phi
    c44, i44 = 50.0, 0.4  # per unit length, arbitrary
    m = (-c44 * phi - i44 * ddphi - b44_per_m * dphi) * case.background_cell
    return t, m


def test_read_moment_dat(tmp_path, box):
    t, m = _synthetic(box, 0.3)
    lines = ["# Moment", "# CofR                : (0 0 0.04)", "#",
             "# Time          \ttotal_x total_y total_z\tpressure_x pressure_y pressure_z\tviscous_x viscous_y viscous_z"]
    for ti, mi in zip(t, m):
        lines.append(f"{ti:.8g}\t {mi:.10g} 0 0\t {0.98 * mi:.10g} 0 0\t {0.02 * mi:.10g} 0 0")
    lines.append(f"{t[5]:.8g}\t {m[5]:.10g} 0 0\t {0.98 * m[5]:.10g} 0 0\t {0.02 * m[5]:.10g} 0 0")  # restart duplicate
    f = tmp_path / "moment.dat"
    f.write_text("\n".join(lines) + "\n")
    data = rc.read_moment_dat(f)
    assert len(data["time"]) == len(t)
    assert np.all(np.diff(data["time"]) > 0)
    assert data["total"][:, 0] == pytest.approx(m, rel=1e-8)
    assert data["viscous"][:, 0] == pytest.approx(0.02 * m, rel=1e-6, abs=1e-12)


def test_section_damping_recovers_known_value(box):
    b44 = 0.3
    t, m = _synthetic(box, b44)
    out = rc.section_damping(box, t, m, 0.98 * m, 0.02 * m)
    assert out["b44_model_per_m"] == pytest.approx(b44, rel=1e-3)
    hat = b44 / (box.rho * box.m(box.beam) ** 4 * math.sqrt(box.gravity / box.m(box.beam)))
    assert out["b44_hat"] == pytest.approx(hat, rel=1e-3)
    assert out["b44_hat_pressure"] + out["b44_hat_viscous"] == pytest.approx(out["b44_hat"], rel=1e-6)
    assert out["amplitude_fitted_deg"] == pytest.approx(10.0, rel=1e-3)
    assert out["cycles"] == 6
    full = out["b44_hat"] * rc.SEA_WATER_DENSITY * box.beam**4 * math.sqrt(box.gravity / box.beam)
    assert out["b44_full_per_m"] == pytest.approx(full)


def test_ikeda_reference_matches_evaluate():
    case = rc.RollSectionCase(keels=True)
    ref = rc.ikeda_reference(case)
    hull = lib.HullForm("box", "box", 100.0, 30.0, 5.0, 7.0, keel_breadth=0.45, keel_length_fraction=1.0)
    res = lib.evaluate(hull, math.radians(10.0), omega=2 * math.pi / case.full_period)
    assert ref["per_m"]["eddy"] == pytest.approx(res.eddy / 100.0)
    assert ref["per_m"]["bilge_keel"] == pytest.approx(res.bilge_keel / 100.0)
    assert ref["per_m"]["wave"] == pytest.approx(res.wave / 100.0)
    assert ref["per_m"]["total"] == pytest.approx(res.total / 100.0)
    # strip theory: linear in length
    h1 = lib.HullForm("box", "box", 1.0, 30.0, 5.0, 7.0, keel_breadth=0.45, keel_length_fraction=1.0)
    r1 = lib.evaluate(h1, math.radians(10.0), omega=2 * math.pi / case.full_period)
    assert r1.total == pytest.approx(res.total / 100.0, rel=1e-9)
    # bare box at its own natural period reproduces the r2 library value at 10 deg
    bare = rc.ikeda_reference(rc.RollSectionCase())
    box_lib = lib.evaluate(lib.HullForm("box", "box", 100.0, 30.0, 5.0, 7.0), math.radians(10.0))
    assert bare["pct_crit_box"]["total"] == pytest.approx(box_lib.pct_total, rel=1e-6)


def test_standard_cases_and_estimates():
    cases = rc.standard_cases()
    assert [c.name for c in cases] == [
        "box_coarse", "rounded_coarse", "box_keels_coarse",
        "box_medium", "rounded_medium", "box_keels_medium",
    ]
    for c in cases:
        s = c.summary()
        assert 1e4 < s["Re_bilge_model"] < 1e5
        assert s["cells_estimate"] > 10000
    coarse = {c.name: c.summary()["cells_estimate"] for c in cases}
    assert coarse["box_medium"] > coarse["box_coarse"]


def test_validation():
    with pytest.raises(ValueError):
        rc.RollSectionCase(shape="chamfer")
    with pytest.raises(ValueError):
        rc.RollSectionCase(mesh="fine")
    with pytest.raises(ValueError):
        rc.RollSectionCase(periods_simulated=4)


def test_openfoam_available_reports_reason(tmp_path):
    ok, note = rc.openfoam_available(str(tmp_path / "etc" / "bashrc"))
    assert isinstance(ok, bool) and note


def test_existing_case_is_kept_unless_overwrite(tmp_path, box):
    d = rc.write_case(box, tmp_path)
    (d / "results").mkdir()
    (d / "results/moment.dat").write_text("finished", encoding="utf-8")
    with pytest.raises(FileExistsError, match="overwrite=True"):
        rc.write_case(box, tmp_path)
    assert (d / "results/moment.dat").is_file()
    rc.write_case(box, tmp_path, overwrite=True)
    assert not (d / "results").exists()


def test_cleanup_keeps_initial_fields(tmp_path, box):
    run = (rc.write_case(box, tmp_path) / "Allrun").read_text(encoding="utf-8")
    assert 'case "$d" in 0|0.orig) continue ;; esac' in run


def test_short_period_keeps_a_graded_run_outside_the_centre():
    case = rc.RollSectionCase(period=3.0)
    assert case.tank_half_length > case.central_half_width


def test_runner_collects_with_saved_settings_and_keeps_cases(tmp_path, capsys):
    script = Path(__file__).parents[2] / "examples/hydrodynamics/roll_damping/cfd_2d/run_roll_cfd_2d.py"
    spec = importlib.util.spec_from_file_location("run_roll_cfd_2d", script)
    runner = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(runner)
    only = ["--work", str(tmp_path), "--only", "box_coarse"]
    assert runner.main([*only, "--scale", "20"]) == 0
    assert runner.main([*only, "--collect"]) == 0
    row = json.loads((tmp_path / "results.json").read_text(encoding="utf-8"))["cases"][0]
    assert row["summary"]["scale"] == 20.0
    with pytest.raises(SystemExit, match="--overwrite"):
        runner.main(only)


@pytest.mark.parametrize("overwrite,angle", [("false", 10), (True, 45)])
def test_failed_replacement_preserves_results(tmp_path, overwrite, angle):
    case = rc.RollSectionCase(period=8, amplitude_deg=angle)
    saved = tmp_path / case.name / "results/moment.dat"
    saved.parent.mkdir(parents=True)
    saved.write_bytes(b"finished")
    with pytest.raises(ValueError):
        rc.write_case(case, tmp_path, overwrite=overwrite)
    assert saved.read_bytes() == b"finished"


def test_legacy_forces_are_not_moments(tmp_path):
    path = tmp_path / "forces.dat"
    path.write_text("0 ((100 0 0) (20 0 0) (0 0 0)) ((3 0 0) (2 0 0) (0 0 0))")
    with pytest.raises(rc.ForcedRollDataError, match="line 1"):
        rc.read_moment_dat(path)


@pytest.mark.parametrize("thickness", [-.02, True, math.inf, .02])
def test_section_projection_needs_thickness_and_resolved_cycles(thickness):
    case = rc.RollSectionCase(period=8, scale=64)
    t = np.linspace(0, 8, 3201)
    moment = -.02 * 5 * case.omega * case.amplitude * np.cos(case.omega * t)
    if thickness == .02:
        full = rc.section_damping(case, t, moment, slab_thickness=.02)
        assert full["b44_model_per_m"] == pytest.approx(5)
        keep = (t <= 4) | (t >= 4.5)
        t, moment = t[keep], moment[keep]
    with pytest.raises(rc.ForcedRollDataError):
        rc.section_damping(case, t, moment, slab_thickness=thickness)


def test_text_cannot_enable_keels():
    with pytest.raises(ValueError, match="keels"):
        rc.RollSectionCase(period=8, keels="false")


def test_skin_friction_has_no_uniform_one_percent_bound():
    from digitalmodel.hydrodynamics import roll_damping_components as dc

    case = rc.RollSectionCase(shape="rounded", period=8.46)
    hull = lib.HullForm("model", "rounded", 1, .6, .1, .14, corner=.03)
    radius = dc.friction_radius(hull.sigma, hull.girth, 1, hull.og)
    friction = dc.friction_damping_laminar(
        case.rho, case.nu, hull.girth, radius, case.amplitude, case.omega)
    eddy = dc.eddy_damping_section(
        case.rho, .6, .1, hull.sigma, hull.og, .03, case.amplitude, case.omega)
    assert friction / (friction + eddy) == pytest.approx(.1721, abs=.0001)
    assert "under 1 %" not in rc.__doc__
