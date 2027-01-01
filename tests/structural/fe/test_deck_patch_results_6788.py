"""Solved CalculiX checks for the deck patch (#6788).

Reader and comparison tests use a synthetic FRD and run everywhere; the
native tests solve with ccx and skip without it.
"""

import datetime
import math
import shutil

import numpy as np
import pytest

from digitalmodel.structural.fe.deck_patch import DeckPatch, build_mesh
from digitalmodel.structural.fe.deck_patch_results import (
    beam_section_stress, pedestal_far_field, read_frd_stress, solve_calculix,
    web_bottom_stress,
)

_LOAD = (5.0e3, -3.0e3, -2.0e5, 4.0e7, -6.0e7, 1.5e7)   # N and N*mm, top centre


def _patch(**kw):
    base = dict(length=1000.0, bay_spacing=500.0, n_bays=2, plate_t=10.0,
                web_h=200.0, web_t=8.0, e_mpa=210000.0, nu=0.3,
                footprint=(250.0, 750.0, 250.0, 750.0), load_n=100000.0,
                supports={"x0": (1, 2, 3), "x1": (2, 3)})
    base.update(kw)
    return DeckPatch(**base)


def _tall(**kw):   # h = 8 r: a mid-height section far from the base and the top
    return _patch(load_n=1.0, pedestal=(250.0, 250.0, 120.0, 960.0, 15.0),
                  pedestal_load=_LOAD, **kw)


def _frd(rows):
    def rec(n, vals):
        return " -1" + f"{n:10d}" + "".join(f"{v:12.5E}" for v in vals)
    out = ["    1C", "    2C                          %d" % len(rows)]
    out += [rec(n, xyz) for n, xyz, _ in rows] + [" -3"]
    out += [" -4  DISP        4    1"] + [rec(n, (0, 0, 0)) for n, _, _ in rows] + [" -3"]
    out += [" -4  STRESS      6    1"]
    out += [rec(n, s) for n, _, s in rows if s is not None] + [" -3", "9999"]
    return "\n".join(out) + "\n"


def test_beam_section_stress_hand_values():
    # A = 2 pi r t = 11309.73 mm^2; I = pi r^3 t = 81430088 mm^4.
    # 360 mm below the top: Mx = 4e7 - 360 * (-3e3) = 4.108e7,
    # My = -6e7 + 360 * 5e3 = -5.82e7 N*mm.
    b = beam_section_stress(_tall(), z=600.0)
    assert b["axial_mpa"] == pytest.approx(-2.0e5 / (2 * math.pi * 120 * 15), rel=1e-12)
    assert b["axial_mpa"] == pytest.approx(-17.684, abs=5e-4)
    i = math.pi * 120 ** 3 * 15
    assert b["cos_mpa"] == pytest.approx(5.82e7 * 120 / i, rel=1e-12)    # -My r / I
    assert b["sin_mpa"] == pytest.approx(4.108e7 * 120 / i, rel=1e-12)   # Mx r / I


def test_reader_and_far_field_on_synthetic_beam_field(tmp_path):
    patch = _tall()
    cx, cy, r, _, t = patch.pedestal
    b = beam_section_stress(patch, z=600.0)
    rows, n = [], 1
    for face in (r - t / 2, r + t / 2):
        for th in np.linspace(0, 2 * math.pi, 16, endpoint=False):
            s = b["axial_mpa"] + face / r * (b["cos_mpa"] * math.cos(th) + b["sin_mpa"] * math.sin(th))
            rows.append((n, (cx + face * math.cos(th), cy + face * math.sin(th), 600.0),
                         (0, 0, s, 0, 0, 0)))
            n += 1
    path = tmp_path / "s.frd"
    path.write_text(_frd(rows))
    xyz, stress = read_frd_stress(path)
    assert xyz.shape == (32, 3) and stress.shape == (32, 6)
    ff = pedestal_far_field(patch, xyz, stress, z=600.0)
    assert ff["n_nodes"] == 32
    assert ff["axial_rel_diff"] < 1e-5 and ff["bending_rel_diff"] < 1e-5
    assert ff["peak_rel_diff"] < 1e-5
    assert ff["n_node_pairs"] == 16
    assert ff["max_node_dev_rel"] < 1e-5
    sampled = max(abs(b["axial_mpa"] + b["cos_mpa"] * math.cos(th) + b["sin_mpa"] * math.sin(th))
                  for th in np.linspace(0, 2 * math.pi, 16, endpoint=False))
    assert ff["fe_node_peak_mpa"] == pytest.approx(sampled, rel=1e-4)   # 16 angles miss the peak


def test_far_field_refuses_a_missing_section(tmp_path):
    path = tmp_path / "e.frd"
    path.write_text(_frd([(1, (0.0, 0.0, 0.0), (0, 0, 0, 0, 0, 0))]))
    xyz, stress = read_frd_stress(path)
    with pytest.raises(ValueError, match="no pedestal nodes"):
        pedestal_far_field(_tall(), xyz, stress, z=600.0)
    with pytest.raises(ValueError, match="pedestal"):
        pedestal_far_field(_patch(), xyz, stress, z=600.0)


def test_reader_refuses_frd_without_stress(tmp_path):
    path = tmp_path / "n.frd"
    path.write_text("    2C   1\n -1         1 0.00000E+00 0.00000E+00 0.00000E+00\n -3\n")
    with pytest.raises(ValueError, match="STRESS"):
        read_frd_stress(path)


_NATIVE = pytest.mark.skipif(shutil.which("ccx") is None, reason="needs CalculiX (ccx)")


@_NATIVE
def test_native_pedestal_far_field_within_5_percent_of_beam_theory(tmp_path):
    patch = _tall()
    xyz, stress = solve_calculix(patch, per_bay=8, work_dir=tmp_path)
    for z in (480.0, 600.0, 720.0):
        ff = pedestal_far_field(patch, xyz, stress, z=z)
        assert ff["axial_rel_diff"] < 0.05
        assert ff["bending_rel_diff"] < 0.05
        assert ff["peak_rel_diff"] < 0.05
        assert ff["node_peak_rel_diff"] < 0.05   # largest node membrane stress


@_NATIVE
def test_native_web_stress_change_over_last_two_ladder_meshes(tmp_path):
    patch = _patch()
    values = []
    for n in (4, 8):     # the last two meshes of mesh_ladder (2, 4, 8)
        xyz, stress = solve_calculix(patch, per_bay=n, work_dir=tmp_path / str(n))
        values.append(web_bottom_stress(patch, xyz, stress, x=500.0, y=500.0))
    assert 100 * abs(values[1] - values[0]) / abs(values[1]) <= 2.0
    assert values[1] > 0           # bottom edge of a sagging stiffener is in tension


def test_reader_refuses_a_truncated_stress_block(tmp_path):
    text = _frd([(1, (0.0, 0.0, 0.0), (1, 2, 3, 4, 5, 6))])
    path = tmp_path / "t.frd"
    path.write_text(text.rsplit(" -3", 1)[0])       # cut before the STRESS terminator
    with pytest.raises(ValueError, match="not terminated"):
        read_frd_stress(path)


def test_pure_axial_load_gives_no_bending_ratio(tmp_path):
    patch = _patch(load_n=1.0, pedestal=(250.0, 250.0, 120.0, 960.0, 15.0),
                   pedestal_load=(0.0, 0.0, -2.0e5, 0.0, 0.0, 0.0))
    cx, cy, r, _, t = patch.pedestal
    axial = -2.0e5 / (2 * math.pi * r * t)
    rows = [(k * 16 + i + 1, (cx + f * math.cos(th), cy + f * math.sin(th), 600.0),
             (0, 0, axial, 0, 0, 0))
            for k, f in enumerate((r - t / 2, r + t / 2))
            for i, th in enumerate(np.linspace(0, 2 * math.pi, 16, endpoint=False))]
    (tmp_path / "a.frd").write_text(_frd(rows))
    ff = pedestal_far_field(patch, *read_frd_stress(tmp_path / "a.frd"), z=600.0)
    assert ff["bending_rel_diff"] is None
    assert ff["axial_rel_diff"] < 1e-5 and ff["peak_rel_diff"] < 1e-5


def _section(patch):
    cx, cy, r, _, t = patch.pedestal
    beam = beam_section_stress(patch, z=600.0)
    # Project the four sides of the per_bay=8 square grid onto the ring.
    rows = []
    for face in (r - t / 2, r + t / 2):
        for i in range(32):
            th = math.atan((i % 8 - 4) / 4) + i // 8 * math.pi / 2
            x, y = math.cos(th), math.sin(th)
            s = beam["axial_mpa"] + face / r * (beam["cos_mpa"] * x + beam["sin_mpa"] * y)
            rows.append((len(rows) + 1, (cx + face * x, cy + face * y, 600.0),
                         (0, 0, s - (16 if i == 23 else 0), 0, 0, 0)))
    return rows


def test_frd_rounding_preserves_peak_and_requires_complete_pairs(tmp_path):
    patch = _patch(length=11000.03, pedestal=(10250.03, 250, 120, 960, 15), pedestal_load=_LOAD)
    rows = _section(patch)
    path = tmp_path / "ring.frd"
    path.write_text(_frd(rows))
    xyz, stress = read_frd_stress(path)
    ff = pedestal_far_field(patch, xyz, stress, 600)
    assert ff["n_node_pairs"] == 32
    assert ff["fe_node_peak_mpa"] == pytest.approx(138.620, abs=0.001)
    assert ff["node_peak_rel_diff"] == pytest.approx(0.1301, abs=0.0001)
    for missing in ([51], [19, 51]):
        with pytest.raises(ValueError, match="coverage"):
            pedestal_far_field(patch, np.delete(xyz, missing, 0), np.delete(stress, missing, 0), 600)
    xyz[51] = xyz[52]
    with pytest.raises(ValueError, match="coverage"):
        pedestal_far_field(patch, xyz, stress, 600)


def test_static_solver_refuses_buckling_steps(tmp_path):
    with pytest.raises(ValueError, match="buckling"):
        solve_calculix(_patch(buckling_modes=1), 8, tmp_path)


def test_frd_refuses_symmetric_gaps_in_last_stress_block(tmp_path):
    patch = _patch(length=11000.05, n_bays=22, pedestal=(10250.05, 10250.03, 120, 960, 15),
                   pedestal_load=_LOAD)
    rows = _section(patch)
    path = tmp_path / "ring.frd"
    path.write_text(_frd(rows))
    result = pedestal_far_field(patch, *read_frd_stress(path), np.int32(600))
    # Pair 24 lies at pi + atan(3/4), so cos = -4/5 and sin = -3/5.
    peak = 2e5 / (2 * math.pi * 120 * 15) + (5.82e7 * 0.8 + 4.108e7 * 0.6) / (
        math.pi * 120**2 * 15) + 16
    assert result["n_node_pairs"] == 32
    assert result["fe_node_peak_mpa"] == pytest.approx(peak, abs=0.0005)
    assert result["node_peak_rel_diff"] > 0.05

    # Keep every coordinate. Losing the peak pair and its three quarter-turn
    # images still leaves a symmetric ring, even with an earlier complete step.
    partial = _frd([(n, xyz, s if n % 8 else None) for n, xyz, s in rows])
    _, header, block = partial.partition(" -4  STRESS")
    for text in (partial, _frd(rows).removesuffix("9999\n") + header + block):
        path.write_text(text)
        with pytest.raises(ValueError, match="STRESS coverage"):
            read_frd_stress(path)


@pytest.mark.parametrize("field", ["xyz", "stress"])
def test_frd_requires_finite_records(tmp_path, field):
    xyz, stress = [0.0] * 3, [0.0] * 6
    (xyz if field == "xyz" else stress)[0] = math.nan
    path = tmp_path / "bad.frd"
    path.write_text(_frd([(1, xyz, stress)]))
    with pytest.raises(ValueError, match=field):
        read_frd_stress(path)


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, math.nan, math.inf, None, np.timedelta64(600, "s"),
    np.datetime64("2025-01-01"), datetime.timedelta(seconds=600), datetime.datetime(2025, 1, 1),
    600 + 0j, "600", "invalid",
])
def test_pedestal_validates_inputs_before_float_conversion(bad):
    patch = _tall()
    _, xyz, stress = zip(*_section(patch))
    for field in ("xyz", "stress", "z"):
        args = dict(xyz=np.array(xyz, dtype=object), stress=np.array(stress, dtype=object), z=600)
        if field == "z":
            args[field] = bad
        else:
            args[field][0, 0] = bad
        with pytest.raises((TypeError, ValueError), match=field):
            pedestal_far_field(patch, **args)


def test_pedestal_requires_all_columns_and_matching_rows():
    patch = _tall()
    _, xyz, stress = zip(*_section(patch))
    xyz, stress = np.array(xyz), np.array(stress)
    with pytest.raises(ValueError, match="stress"):
        pedestal_far_field(patch, xyz, stress[:, :5], 600)
    with pytest.raises(ValueError, match="xyz"):
        pedestal_far_field(patch, xyz[:, :2], stress, 600)
    with pytest.raises(ValueError, match="rows"):
        pedestal_far_field(patch, xyz, stress[:-1], 600)


def test_pure_torsion_has_no_relative_axial_stress_measures():
    patch = _patch(pedestal=(250, 250, 120, 960, 15), pedestal_load=(0, 0, 0, 0, 0, 15e6))
    _, xyz, stress = zip(*_section(patch))
    result = pedestal_far_field(patch, xyz, stress, 600)
    assert result["beam_peak_mpa"] == 0
    assert result["fe_node_peak_mpa"] == 16
    for key in ("peak_rel_diff", "node_peak_rel_diff", "max_node_dev_rel",
                "node_dev_harmonics_rel", "node_dev_residual_rel"):
        assert result[key] is None


@pytest.mark.parametrize("bad", [None, math.nan, math.inf])
def test_pedestal_refuses_missing_axial_stress(bad):
    patch = _tall()
    _, xyz, stress = zip(*_section(patch))
    stress = np.array(stress, dtype=float)
    stress[:, 2] = bad
    with pytest.raises(ValueError, match="finite"):
        pedestal_far_field(patch, xyz, stress, 600)


def test_frd_nonradial_shell_normals_preserve_midside_peak(tmp_path):
    patch = _patch(length=11000.05, n_bays=22, pedestal=(10250.05, 10250.05, 125, 960, 24),
                   pedestal_load=_LOAD)
    mesh = build_mesh(patch, 4)
    centre = np.array(patch.pedestal[:2])
    ring = mesh.nodes[mesh.nodes[:, 2] == 600, :2] - centre
    assert len(ring) == 16
    # The chord normal bisects the adjacent corner radii. At each corner
    # the two quadratic edge normals average to the radial direction by symmetry.
    rows = []
    for i, point in enumerate(ring):
        normal = ring[i - 1] + ring[(i + 1) % len(ring)] if i % 2 else point
        normal = normal / np.linalg.norm(normal)
        extra = 16 if np.allclose(point, 125 * np.array([-2, -1]) / math.sqrt(5)) else 0
        for offset in (-12, 12):
            x, y = point + offset * normal
            sigma = (-2e5 / (2 * math.pi * 125 * 24)
                     + (5.82e7 * x + 4.108e7 * y) / (math.pi * 125**3 * 24) - extra)
            rows.append((len(rows) + 1, (*(centre + (x, y)), 600), (0, 0, sigma, 0, 0, 0)))
    path = tmp_path / "expanded.frd"
    path.write_text(_frd(rows))
    result = pedestal_far_field(patch, *read_frd_stress(path), np.int32(600))
    # The FRD rounds the two face magnitudes to 80.7282 and 92.0534 MPa.
    peak = (80.7282 + 92.0534) / 2
    beam = (2e5 / (2 * math.pi * 125 * 24)
            + math.hypot(5.82e7, 4.108e7) / (math.pi * 125**2 * 24))
    assert result["n_node_pairs"] == 16
    assert result["beam_peak_mpa"] == pytest.approx(beam)
    assert result["fe_node_peak_mpa"] == pytest.approx(peak)
    assert result["node_peak_rel_diff"] == pytest.approx(peak / beam - 1)
    assert result["node_peak_rel_diff"] > 0.05


def test_frd_checks_declared_coordinate_count(tmp_path):
    rows = _section(_tall())
    path = tmp_path / "short.frd"
    # Drop the same eight IDs from all blocks, leaving the original 2C header.
    lines = _frd(rows).splitlines()
    path.write_text("\n".join(line for line in lines
                              if not line.startswith(" -1") or int(line[3:13]) % 8))
    with pytest.raises(ValueError, match="coordinate count"):
        read_frd_stress(path)


def test_pedestal_rejects_symmetric_holes_even_with_consistent_header(tmp_path):
    patch = _tall()
    path = tmp_path / "holes.frd"
    path.write_text(_frd([row for row in _section(patch) if row[0] % 8]))
    with pytest.raises(ValueError, match="coverage"):
        pedestal_far_field(patch, *read_frd_stress(path), 600)


def test_pedestal_requires_midsides_at_every_through_thickness_node():
    patch = _tall()
    _, xyz, stress = zip(*_section(patch))
    # Only corner pairs remain. Each corner also has a mid-wall node in
    # the expanded quadratic solid, so this cannot be a coarser section.
    inner, outer = np.split(np.array(xyz), 2)
    xyz = np.vstack([inner[::2], outer[::2], (inner[::2] + outer[::2]) / 2])
    with pytest.raises(ValueError, match="coverage"):
        pedestal_far_field(patch, xyz, np.zeros((len(xyz), 6), dtype=np.int32), 600)


def test_isolated_section_checked_against_mesh_refinement():
    patch = _tall()
    _, xyz, stress = zip(*_section(patch))
    result = pedestal_far_field(patch, xyz, stress, 600, per_bay=np.int32(8))
    assert result["n_node_pairs"] == 32
    # Every other station is itself a complete coarser grid.
    with pytest.raises(ValueError, match="coverage"):
        pedestal_far_field(patch, xyz[::2], stress[::2], 600, per_bay=8)
    for bad in (0, -1, 8.5, True, np.bool_(True), np.ma.masked, math.nan, math.inf, None,
                np.timedelta64(8, "s"), np.datetime64("2025-01-01"), 8 + 0j, "8", "invalid"):
        with pytest.raises((TypeError, ValueError), match="per_bay"):
            pedestal_far_field(patch, xyz, stress, 600, per_bay=bad)


def test_frd_refuses_duplicate_coordinate_id(tmp_path):
    rows = _section(_tall())
    path = tmp_path / "duplicate.frd"
    lines = _frd(rows).splitlines()
    lines.insert(2, lines[2])
    path.write_text("\n".join(lines))
    with pytest.raises(ValueError, match="duplicate FRD coordinate"):
        read_frd_stress(path)


def test_vertical_midside_section_checked_against_top_ring():
    patch = _tall()
    _, xyz, _ = zip(*_section(patch))
    inner, outer = np.split(np.array(xyz), 2)
    top = np.vstack([inner, outer, (inner[::2] + outer[::2]) / 2])
    top[:, 2] = 960
    # Halfway up a vertical edge, the ring has only the corner directions.
    edge = np.vstack([inner[::2], outer[::2]])
    edge[:, 2] = 570
    coords = np.vstack([top, edge])
    result = pedestal_far_field(patch, coords, np.zeros((len(coords), 6)), 570)
    assert result["n_node_pairs"] == 16
    partial = np.vstack([top, edge[::2]])
    with pytest.raises(ValueError, match="coverage"):
        pedestal_far_field(patch, partial, np.zeros((len(partial), 6)), 570)
