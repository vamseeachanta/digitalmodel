"""Multi-region hull ingestion: hull + interpenetrating appendages (#2023).

WHAT THESE TESTS DEFEND
-----------------------
A rudder and a propeller boss arrive as their own closed bodies that overlap
the hull. Four things can go wrong, and every one of them meshes and solves:

  * MERGING them. Two interpenetrating closed bodies concatenated into one
    triangle soup are non-manifold where they cross. The ingestion lane exists
    to refuse that, so the appendages must come out as SEPARATE STLs, each
    closed on its own.
  * PLACING them independently. An appendage inferred on its own gets its own
    unit guess, its own forward axis and its own keel datum; the rudder ends up
    amidships, at the wrong size, and the case still runs.
  * SUMMING their wetted areas. Part of the appendage is inside the hull and
    part of the hull is inside the appendage; neither is wetted. The sum is an
    upper bound. It is also the denominator of every reported coefficient.
  * ASSUMING the centreplane cuts them. The bodies STRADDLE y = 0, and a body
    that is not cleanly cut there leaves snappyHexMesh unable to tell inside
    from outside -- it keeps the interior as fluid and the solve converges.

Every fixture here is a synthetic closed box built in pure Python, so the
suite never needs a CAD kernel or a client file. Two interpenetrating boxes
exercise the same code path a rudder does; a box's areas and volumes are known
in closed form, so the assertions are arithmetic and not a previous run.
"""

from __future__ import annotations

import json
import math
import os
import subprocess
import sys
import threading
from pathlib import Path
from typing import Dict, List, Tuple

import numpy as np
import pytest

from digitalmodel.naval_architecture.appendage_submergence import (
    Attitude,
    check_submergence,
    submergence_report,
)
from digitalmodel.naval_architecture.hull_ingest import (
    HullIngestError,
    HullTransform,
    NotWatertightError,
    ingest_triangles,
)
from digitalmodel.naval_architecture.solid_occlusion import (
    SolidIndex,
    classify_wetted_area,
)
from digitalmodel.naval_architecture.symmetry_cut import (
    check_symmetry_cut,
    plane_section,
)

Vec3 = Tuple[float, float, float]
Tri = Tuple[Vec3, Vec3, Vec3]


# --------------------------------------------------------------------------- #
#  Synthetic closed bodies
# --------------------------------------------------------------------------- #

def closed_box(
    x: Tuple[float, float], y: Tuple[float, float], z: Tuple[float, float]
) -> List[Tri]:
    """A watertight axis-aligned box with outward-consistent normals."""
    (x0, x1), (y0, y1), (z0, z1) = x, y, z

    def quad(a: Vec3, b: Vec3, c: Vec3, d: Vec3) -> List[Tri]:
        return [(a, b, c), (a, c, d)]

    p000, p100 = (x0, y0, z0), (x1, y0, z0)
    p110, p010 = (x1, y1, z0), (x0, y1, z0)
    p001, p101 = (x0, y0, z1), (x1, y0, z1)
    p111, p011 = (x1, y1, z1), (x0, y1, z1)
    tris: List[Tri] = []
    tris += quad(p000, p010, p110, p100)   # -z
    tris += quad(p001, p101, p111, p011)   # +z
    tris += quad(p000, p100, p101, p001)   # -y
    tris += quad(p010, p011, p111, p110)   # +y
    tris += quad(p000, p001, p011, p010)   # -x
    tris += quad(p100, p110, p111, p101)   # +x
    return tris


#: A barge, and an appendage that pierces its aft face while straddling the
#: centreplane -- the two properties a rudder has that a hull does not.
HULL = closed_box((0.0, 20.0), (-3.0, 3.0), (0.0, 4.0))
FIN = closed_box((-1.0, 1.0), (-0.5, 0.5), (1.0, 3.0))
DRAFT = 3.0


def ingest(tmp_path: Path, **kwargs):
    return ingest_triangles(
        HULL,
        tmp_path,
        units_in="m",
        forward="+x",
        draft_m=DRAFT,
        **kwargs,
    )


# --------------------------------------------------------------------------- #
#  Separate STLs, each closed
# --------------------------------------------------------------------------- #

def test_each_appendage_is_emitted_as_its_own_closed_stl(tmp_path: Path) -> None:
    """One file per region, and the closure recorded per region.

    Not one merged surface: the bodies interpenetrate, so their concatenation
    is not a manifold, and snappyHexMesh does not need it to be one -- it
    forms the union from per-surface inside/outside tests.
    """
    boss = closed_box((-1, 1), (1, 2), (1, 2))
    manifest = ingest(tmp_path, appendages={"fin": FIN, "boss": boss})
    block = manifest.to_dict()["regions"]

    assert (tmp_path / "hull.stl").is_file()
    assert (tmp_path / "fin.stl").is_file()
    assert (tmp_path / "boss.stl").is_file()

    names = [r["name"] for r in block["regions"]]
    assert names[0] == "hull", "the hull must lead; its patch name is frozen"
    assert set(names) == {"hull", "fin", "boss"}
    for region in block["regions"]:
        assert region["watertight"] is True
        assert region["open_edge_count"] == 0
        assert region["nonmanifold_edge_count"] == 0
        assert region["n_triangles"] > 0


def test_a_hull_only_ingest_carries_no_regions_block(tmp_path: Path) -> None:
    """The single-surface manifest is unchanged, key for key.

    Asserted because every downstream consumer reads this file, and a new
    top-level key that appears unconditionally is a contract change dressed as
    a feature.
    """
    data = ingest(tmp_path).to_dict()
    assert "regions" not in data


def test_an_open_appendage_is_refused_by_name(tmp_path: Path) -> None:
    """A leaky appendage fails the SAME gate the hull does.

    snappy decides what is solid from a per-surface inside/outside test. On an
    open surface that test keeps the interior, so the rudder becomes a
    fluid-filled shell and the solve converges to a resistance that includes
    the drag of a cavity.
    """
    torn = FIN[:-2]
    with pytest.raises(NotWatertightError) as excinfo:
        ingest(tmp_path, appendages={"fin": torn})
    assert "fin" in str(excinfo.value)
    assert not (tmp_path / "fin.stl").exists()


def test_flat_appendage_after_mm_conversion(tmp_path: Path) -> None:
    # All four vertices satisfy 100 * (z - 2010) = x + y in mm.
    a, b = (-1000, 0, 2000), (0, 0, 2010)
    c, d = (-1000, 1000, 2010), (0, 1000, 2020)
    flat = [(a, b, c), (a, d, b), (a, c, d), (b, d, c)]
    hull = closed_box((0, 20000), (-3000, 3000), (0, 4000))
    with pytest.raises(ValueError, match="volume"):
        ingest_triangles(hull, tmp_path, units_in="mm", forward="+x",
                         draft_m=DRAFT, appendages={"fin": flat})
    assert not (tmp_path / "fin.stl").exists()


@pytest.mark.parametrize("inner_first", [False, True])
def test_nested_shells_refused_before_displacement(tmp_path: Path, inner_first: bool) -> None:
    from digitalmodel.naval_architecture.kcs_geometry import orient_consistently

    # At z = 3, adding the inner 8 × 3 × 2 m shell would exceed the
    # 10 × 4 × 3 m outer envelope by 48 m³. Winding cannot identify a void.
    outer = closed_box((0, 10), (-2, 2), (0, 4))
    inner = closed_box((1, 9), (-1.5, 1.5), (0.5, 2.5))
    tris = inner + outer if inner_first else outer + [face[::-1] for face in inner]
    with pytest.raises(ValueError, match="nested"):
        ingest_triangles(tris, tmp_path, units_in="m", forward="+x", draft_m=3)
    assert not list(tmp_path.iterdir())
    with pytest.raises(ValueError, match="nested"):
        orient_consistently(tris, require_volume=True)


@pytest.mark.parametrize("reverse_order", [False, True])
@pytest.mark.parametrize("second", [
    # At draft 3, all 8 × 3 × 2.5 = 60 m³ lie inside the 120 m³ envelope.
    closed_box((1, 9), (-1.5, 1.5), (0.5, 5)),
    # A transverse box crosses both sides without any vertex inside either box.
    closed_box((4, 6), (-3, 3), (1, 2)),
    # A flush patch has no transverse edge crossing.
    closed_box((4, 6), (2, 3), (1, 2)),
], ids=["through-deck", "through-sides", "flush"])
def test_intersecting_shells_refused_before_publication(
    tmp_path: Path, second: List[Tri], reverse_order: bool,
) -> None:
    from digitalmodel.naval_architecture.kcs_geometry import orient_consistently

    hull = closed_box((0, 10), (-2, 2), (0, 4))
    tris = second + hull if reverse_order else hull + [face[::-1] for face in second]
    with pytest.raises(ValueError, match="intersecting"):
        ingest_triangles(tris, tmp_path, units_in="m", forward="+x", draft_m=3)
    assert not list(tmp_path.iterdir())
    for require_volume in (False, True):
        with pytest.raises(ValueError, match="intersecting"):
            orient_consistently(tris, require_volume=require_volume)


def test_disjoint_shell_inside_bounds_is_allowed() -> None:
    from digitalmodel.naval_architecture.kcs_geometry import enclosed_volume, orient_consistently

    # The tetrahedron ends at x + y + z = 6. The cube starts at 9,
    # inside its coordinate bounds but entirely outside the solid.
    a, b, c, d = (0, 0, 0), (6, 0, 0), (0, 6, 0), (0, 0, 6)
    tetra = [(a, c, b), (a, b, d), (a, d, c), (b, c, d)]
    cube = closed_box((3, 4), (3, 4), (3, 4))
    tris = np.array(tetra + [face[::-1] for face in cube], dtype=np.int32)
    oriented = orient_consistently(tris, quantise=np.int32(9), require_volume=True)
    assert enclosed_volume(oriented, 6) == pytest.approx(6**3 / 6 + 1)


def test_solid_fin_cannot_mask_a_flat_component(tmp_path: Path) -> None:
    # The 4 m³ fin exposes 7 m²; its top lies in the waterplane z = 3.
    # A separate double-sided square adds 2 m².
    a, b = (-1, 1, 1), (0, 1, 1)
    c, d = (-1, 2, 1), (0, 2, 1)
    flat = [(a, b, c), (a, d, b), (a, c, d), (b, d, c)]
    with pytest.raises(ValueError, match="volume"):
        ingest(tmp_path, appendages={"fin": FIN + flat})
    assert not (tmp_path / "fin.stl").exists()

    # Two disjoint solids in one region remain valid.
    box = closed_box((-2, -1), (1, 2), (1, 2))
    data = ingest(tmp_path / "solid", appendages={"fin": FIN + box}).to_dict()
    assert _region(data, "fin")["wetted_area_external_m2"] == pytest.approx(7 + 6)


@pytest.mark.parametrize("flat_first", [False, True])
def test_float32_flat_component_cannot_inflate_fin_area(tmp_path: Path, flat_first: bool) -> None:
    # In tenths of a metre d = b + c - a. Rounding the four heights to
    # float32 leaves one ULP of apparent thickness over a unit square.
    a, b = (-1, 1, 1.1), (0, 1, 1.2)
    c, d = (-1, 2, 1.2), (0, 2, 1.3)
    flat = [(a, b, c), (a, d, b), (a, c, d), (b, d, c)]
    fin = np.asarray(flat + FIN if flat_first else FIN + flat, dtype=np.float32)
    za, zb, zc, zd = (float(np.float32(p[2])) for p in (a, b, c, d))
    assert abs(za + zd - zb - zc) == 2**-23

    with pytest.raises(ValueError, match="volume"):
        ingest(tmp_path, appendages={"fin": fin})
    assert not list(tmp_path.iterdir())

    # Only the aft face and half of each side and the bottom are exposed;
    # the top lies in the waterplane z = 3.
    data = ingest(tmp_path, appendages={"fin": np.asarray(FIN, dtype=np.float32)}).to_dict()
    assert _region(data, "fin")["wetted_area_external_m2"] == pytest.approx(2 + 2 * 2 + 1)


def test_source_precision_survives_scaling_and_mixed_triangles(tmp_path: Path) -> None:
    # The heights form an arithmetic progression in mm before storage.
    a, b = (-1000, 1000, 1100.1), (0, 1000, 1100.2)
    c, d = (-1000, 2000, 1100.2), (0, 2000, 1100.3)
    flat = np.asarray([(a, b, c), (a, d, b), (a, c, d), (b, d, c)], dtype=np.float32)
    hull = np.asarray(HULL) * 1000
    fin = (np.asarray(FIN) * 1000).tolist() + list(flat)
    with pytest.raises(ValueError, match="volume"):
        ingest_triangles(hull, tmp_path, units_in="mm", forward="+x",
                         draft_m=DRAFT, appendages={"fin": fin})
    assert not list(tmp_path.iterdir())


@pytest.mark.parametrize("boxed", [False, True])
def test_volume_gate_uses_the_source_precision_of_each_shell(boxed: bool) -> None:
    from digitalmodel.naval_architecture.kcs_geometry import orient_consistently

    # At z = 1 the float32 spacing is 2**-23. The same thickness is
    # well resolved in float64 even beside a separate float32 fin.
    thin = closed_box((0, 1), (1, 2), (1, 1 + 2**-23))
    wide = np.asarray(FIN, dtype=np.float32)
    assert len(orient_consistently(list(wide) + thin, require_volume=True)) == 24
    narrow = np.asarray(thin, dtype=np.float32)
    if boxed:
        narrow = [[[np.asarray(x) for x in p] for p in face] for face in narrow]
    with pytest.raises(ValueError, match="volume"):
        orient_consistently(narrow, require_volume=True)


def test_storage_roundoff_requires_one_complete_finite_face() -> None:
    from digitalmodel.naval_architecture.kcs_geometry import _storage_roundoff

    # Four float32 steps at 1 m, including a coordinate stored as a 0-d array.
    face = [[0, 0, 0], [1, 0, 0], [0, 1, np.array(1, dtype=np.float32)]]
    assert _storage_roundoff(face) == 4 * 2**-23
    assert _storage_roundoff(np.ones((3, 3), dtype=np.int32)) == 0
    for bad in (True, np.bool_(True), np.ma.masked, None, np.nan, np.inf, 1j,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), "bad"):
        face[-1][-1] = bad
        with pytest.raises(ValueError):
            _storage_roundoff(face)
    with pytest.raises(ValueError):
        _storage_roundoff(np.zeros((3, 2)))


def test_inclined_flat_strip_is_refused_beside_a_solid_fin_in_mm(
    tmp_path: Path,
) -> None:
    # d = b + c - a, so the four vertices are exactly coplanar. The strip is
    # 28 mm wide and inclined, so the triple products cancel; a datum-only
    # bound accepted it and reported 8.282021 m² for the 8 m² fin.
    a, b = (-3800, 550, 0), (0, 2850, 2500)
    c, d = (-3820, 570, 0), (-20, 2870, 2500)
    assert all(d[i] == b[i] + c[i] - a[i] for i in range(3))
    flat = [(a, b, c), (a, d, b), (a, c, d), (b, d, c)]
    fin_mm = [tuple(tuple(1000 * x for x in p) for p in tri) for tri in FIN]
    hull = closed_box((0, 20000), (-3000, 3000), (0, 4000))
    with pytest.raises(ValueError, match="volume"):
        ingest_triangles(hull, tmp_path, units_in="mm", forward="+x",
                         draft_m=DRAFT, appendages={"fin": fin_mm + flat})
    assert not (tmp_path / "fin.stl").exists()


def test_welding_cannot_give_a_flat_square_volume(tmp_path: Path) -> None:
    # Only a is within the default weld tolerance of the fin. Snapping it
    # down by 0.00005 m creates a false volume of 0.00005 / 6 m³.
    a, b = (-1, 0.5, 1.00005), (-2, 0.5, 1.00005)
    c, d = (-1, 1.5, 1.00005), (-2, 1.5, 1.00005)
    square = [(a, b, c), (a, d, b), (a, c, d), (b, d, c)]
    for tris in (FIN + square, square + FIN):
        with pytest.raises(ValueError, match="volume"):
            ingest(tmp_path, appendages={"fin": tris})
        assert not list(tmp_path.iterdir())


def test_weld_bound_is_local_to_the_component_and_accepts_a_repaired_seam() -> None:
    from digitalmodel.naval_architecture.hull_regions import prepare_appendage
    from digitalmodel.naval_architecture.kcs_geometry import orient_consistently

    # A small gap in an otherwise solid fin must still be repaired. Its
    # movement allowance would exceed the volume of the separate small box.
    fin = list(FIN)
    fin[-1] = (*fin[-1][:2], (1.00005, -0.5, 3.0))
    cube = closed_box((2, 2.01), (1, 1.01), (1, 1.01))
    region = prepare_appendage("fin", fin + cube, scale_to_m=np.int32(1),
                               forward="+x", offset=(0, 0, 0), weld_tolerance=1e-4)
    assert region.watertight
    assert region.triangles == tuple(FIN + cube)

    for bad in (False, np.bool_(True), np.ma.masked, None, np.nan, 1j,
                np.datetime64("2026-01-01"), np.timedelta64(1, "s"), "bad", -1):
        with pytest.raises(ValueError, match="weld_displacements"):
            orient_consistently(FIN, require_volume=True,
                                weld_displacements=[0] * (len(FIN) - 1) + [bad])


@pytest.mark.parametrize("region", ["hull", "fin"])
@pytest.mark.parametrize("stretch", [1, 2])
def test_missing_x_at_every_vertex_is_refused(tmp_path: Path, region: str, stretch: int) -> None:
    # Both hidden shapes are valid solids. No hidden x may reach the export.
    if region == "hull":
        box = closed_box((0, 20 * stretch), (-3, 3), (0, 4))
    else:
        box = closed_box((-stretch, 1), (-0.5, 0.5), (1, 3))
    masked = [
        tuple(np.ma.array(p, mask=[True, False, False]) for p in tri)
        for tri in box
    ]
    with pytest.raises(ValueError, match="coordinates"):
        if region == "hull":
            ingest_triangles(masked, tmp_path, units_in="m", forward="+x", draft_m=DRAFT)
        else:
            ingest(tmp_path, appendages={"fin": masked})
    assert not list(tmp_path.iterdir())


def test_read_only_hull_keeps_previous_fin(tmp_path: Path) -> None:
    ingest(tmp_path, appendages={"fin": FIN})
    before = {p.name: p.read_bytes() for p in tmp_path.iterdir()}
    hull = tmp_path / "hull.stl"
    mode = hull.stat().st_mode
    hull.chmod(0o444)
    try:
        larger = closed_box((-2, 1), (-0.5, 0.5), (1, 3))
        with pytest.raises(PermissionError):
            ingest(tmp_path, appendages={"fin": larger})
        assert {p.name: p.read_bytes() for p in tmp_path.iterdir()} == before
    finally:
        hull.chmod(mode)


def test_failed_manifest_publication_restores_all_stls(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    ingest(tmp_path, appendages={"fin": FIN})
    before = {p.name: p.read_bytes() for p in tmp_path.iterdir()}
    replace = os.replace

    def fail_manifest(src, dst):
        if Path(dst) == tmp_path / "hull_manifest.json":
            raise OSError("manifest replacement failed")
        return replace(src, dst)

    monkeypatch.setattr(os, "replace", fail_manifest)
    longer = closed_box((0, 25), (-3, 3), (0, 4))
    larger = closed_box((-2, 1), (-0.5, 0.5), (1, 3))
    # A boss clear of the fin: coincident patches would need a geometric union.
    boss = closed_box((-1, 1), (1, 2), (1, 2))
    with pytest.raises(OSError, match="manifest replacement failed"):
        ingest_triangles(longer, tmp_path, units_in="m", forward="+x",
                         draft_m=DRAFT, appendages={"fin": larger, "boss": boss})
    assert {p.name: p.read_bytes() for p in tmp_path.iterdir()} == before


#: Audit-hook state for the interleaving tests. Hooks cannot be removed, so
#: the hook installed once below is inert unless a test arms it.
_RACE: dict = {}


def _race_hook(event: str, args: tuple) -> None:
    armed = _RACE.get("target")
    if (
        armed is not None
        and event == "os.rename"
        and threading.current_thread().name == "first"
        and Path(args[1]) == armed
    ):
        _RACE["ready"].set()
        _RACE["resume"].wait(30)
        raise PermissionError(f"{armed.name} locked by a reader")


sys.addaudithook(_race_hook)


def _region_volumes(out: Path) -> dict:
    record = json.loads((out / "hull_manifest.json").read_text())
    return {r["name"]: r["displaced_volume_m3"] for r in record["regions"]["regions"]}


@pytest.mark.parametrize("existing", [False, True])
def test_failed_publisher_cannot_roll_back_a_later_export(
    tmp_path: Path, existing: bool
) -> None:
    """A rollback removes or restores only what its own publisher wrote."""
    out, reference = tmp_path / "out", tmp_path / "reference"
    out.mkdir()
    reference.mkdir()
    larger = closed_box((-2, 1), (-0.5, 0.5), (1, 3))
    ingest(reference, appendages={"fin": larger})
    if existing:
        ingest(out, appendages={"fin": FIN})
    _RACE.update(target=out / "hull.stl", ready=threading.Event(),
                 resume=threading.Event())
    errors: list = []

    def first() -> None:
        try:
            ingest(out, appendages={"fin": FIN})
        except PermissionError as exc:
            errors.append(exc)

    def second() -> None:
        ingest(out, appendages={"fin": larger})

    one = threading.Thread(target=first, name="first")
    two = threading.Thread(target=second, name="second")
    try:
        one.start()
        assert _RACE["ready"].wait(30)
        two.start()
        two.join(0.5)
        # The second publisher waits for the first to finish its rollback.
        assert two.is_alive()
    finally:
        _RACE["resume"].set()
        one.join(30)
        two.join(30)
        _RACE.clear()
    assert len(errors) == 1
    for name in ("hull.stl", "fin.stl"):
        assert (out / name).read_bytes() == (reference / name).read_bytes()
    assert _region_volumes(out) == _region_volumes(reference)
    assert _region_volumes(out)["fin"] == pytest.approx(6.0)


def test_publication_waits_for_a_lock_held_by_another_process(
    tmp_path: Path,
) -> None:
    holder = subprocess.Popen(
        [sys.executable, "-c",
         "import sys; from pathlib import Path\n"
         "from digitalmodel.naval_architecture.hull_ingest import _publish_lock\n"
         "with _publish_lock(Path(sys.argv[1])):\n"
         "    print('locked', flush=True); sys.stdin.read()\n",
         str(tmp_path)],
        stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True,
    )
    done = threading.Event()
    try:
        assert holder.stdout.readline().strip() == "locked"
        worker = threading.Thread(
            target=lambda: (ingest(tmp_path, appendages={"fin": FIN}), done.set())
        )
        worker.start()
        assert not done.wait(0.5)
        assert not (tmp_path / "hull.stl").exists()
    finally:
        holder.stdin.close()
        holder.wait(30)
    worker.join(30)
    assert done.is_set()
    assert _region_volumes(tmp_path)["fin"] == pytest.approx(4.0)


def test_publish_lock_refuses_a_symbolic_link(tmp_path: Path) -> None:
    from digitalmodel.naval_architecture.hull_ingest import _publish_lock

    elsewhere = tmp_path / "elsewhere"
    elsewhere.write_text("")
    (tmp_path / ".hull-publish.lock").symlink_to(elsewhere)
    with pytest.raises(ValueError, match="symbolic link"):
        with _publish_lock(tmp_path):
            pass


@pytest.mark.parametrize("locked", [("fin.stl",), ("fin.stl", "hull.stl")])
def test_failed_rollback_keeps_and_reports_original_stls(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, locked: tuple[str, ...]
) -> None:
    ingest(tmp_path, appendages={"fin": FIN})
    before = {p.name: p.read_bytes() for p in tmp_path.iterdir()}
    replace = os.replace
    restoring = False
    blocked = {}

    def locked_replace(src, dst):
        nonlocal restoring
        if Path(dst) == tmp_path / "hull_manifest.json":
            restoring = True
            raise PermissionError("manifest locked")
        if restoring and Path(dst).name in locked:
            blocked[Path(dst)] = Path(src)
            raise PermissionError(f"{Path(dst).name} locked")
        return replace(src, dst)

    longer = closed_box((0, 25), (-3, 3), (0, 4))
    larger = closed_box((-2, 1), (-0.5, 0.5), (1, 3))
    # A boss clear of the fin: coincident patches would need a geometric union.
    boss = closed_box((-1, 1), (1, 2), (1, 2))
    with monkeypatch.context() as patch:
        patch.setattr(os, "replace", locked_replace)
        with pytest.raises(OSError) as error:
            ingest_triangles(longer, tmp_path, units_in="m", forward="+x",
                             draft_m=DRAFT, appendages={"fin": larger, "boss": boss})

    # Rollback continues past locked files, including removal of the new boss.
    assert not (tmp_path / "boss.stl").exists()
    assert set(blocked) == {tmp_path / name for name in locked}
    for target, backup in blocked.items():
        assert target.read_bytes() != before[target.name]
        assert backup.is_file()
        assert backup.read_bytes() == before[target.name]
        assert str(backup) in str(error.value)
        backup.replace(target)  # The reader has released the file.
    assert "manifest locked" in str(error.value)
    assert "rollback incomplete" in str(error.value)
    assert {p.name: p.read_bytes() for p in tmp_path.iterdir() if p.is_file()} == before


@pytest.mark.parametrize("field", ["triangles", "draft_m", "weld_tolerance", "subdivision_depth"])
def test_hull_input_checks_precede_numeric_coercion(tmp_path: Path, field: str) -> None:
    for bad in (False, np.bool_(True), np.ma.masked, np.nan, np.inf, 1j,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), "1", "bad"):
        hull = [list(map(list, tri)) for tri in HULL]
        options = {"draft_m": DRAFT, "weld_tolerance": 0.0, "subdivision_depth": 1}
        if field == "triangles":
            hull[0][1][2] = bad
        else:
            options[field] = bad
        with pytest.raises((TypeError, ValueError)):
            ingest_triangles(hull, tmp_path, units_in="m", forward="+x",
                             appendages={"fin": FIN}, **options)
        assert not list(tmp_path.iterdir())

    ingest_triangles(np.array(HULL, dtype=np.int32), tmp_path, units_in="m",
                     forward="+x", draft_m=np.int32(3), weld_tolerance=np.int32(0),
                     subdivision_depth=np.int32(1), appendages={"fin": FIN})


def test_output_names_cannot_escape_the_staging_directory(tmp_path: Path) -> None:
    with pytest.raises(ValueError, match="name"):
        ingest(tmp_path / "out", appendages={"../fin": FIN})
    assert not (tmp_path / "fin.stl").exists()


@pytest.mark.parametrize("region", ["hull", "appendage"])
@pytest.mark.parametrize("existing", [False, True], ids=["fresh", "replacement"])
def test_colon_in_region_name_is_refused_before_staging(
    tmp_path: Path, region: str, existing: bool
) -> None:
    out = tmp_path / "export"
    if existing:
        ingest(out, appendages={"fin": FIN})
        before = {p.name: p.read_bytes() for p in out.iterdir()}

    larger = closed_box((-2, 1), (-0.5, 0.5), (1, 3))
    hull = "Hull:Port" if region == "hull" else "hull"
    fin = "Rudder:Port" if region == "appendage" else "fin"
    with pytest.raises(ValueError, match="colon"):
        ingest(out, stl_name=hull, appendages={fin: larger if existing else FIN})

    if existing:
        assert {p.name: p.read_bytes() for p in out.iterdir()} == before
    else:
        assert not out.exists()


def test_prepare_appendage_refuses_colon_in_name() -> None:
    from digitalmodel.naval_architecture.hull_regions import prepare_appendage

    with pytest.raises(ValueError, match="colon"):
        prepare_appendage("Rudder:Port", FIN, scale_to_m=1, forward="+x",
                          offset=(0, 0, 0), weld_tolerance=0)


def test_a_refused_appendage_keeps_the_previous_export(tmp_path: Path) -> None:
    ingest(tmp_path, appendages={"fin": FIN})
    names = ("hull.stl", "fin.stl", "hull_manifest.json")
    before = {n: (tmp_path / n).read_bytes() for n in names}

    a, b = (-1, 1, 1), (0, 1, 1)
    c, d = (-1, 2, 1), (0, 2, 1)
    flat = [(a, b, c), (a, d, b), (a, c, d), (b, d, c)]
    longer = closed_box((0.0, 25.0), (-3.0, 3.0), (0.0, 4.0))
    with pytest.raises(ValueError, match="volume"):
        ingest_triangles(longer, tmp_path, units_in="m", forward="+x",
                         draft_m=DRAFT, appendages={"fin": FIN + flat})
    assert {n: (tmp_path / n).read_bytes() for n in names} == before

    # A valid re-ingest still replaces all three files.
    ingest_triangles(longer, tmp_path, units_in="m", forward="+x",
                     draft_m=DRAFT, appendages={"fin": FIN})
    assert (tmp_path / "hull.stl").read_bytes() != before["hull.stl"]


@pytest.mark.parametrize(
    "bad",
    [True, np.bool_(True), float("nan"), float("inf"), None, 1j,
     np.timedelta64(1, "s"), np.datetime64("2026-01-01"), "1"],
    ids=repr,
)
def test_appendage_coordinates_outside_the_domain_are_refused(
    tmp_path: Path, bad: object
) -> None:
    fin = [list(map(list, tri)) for tri in FIN]
    fin[-1][-1][0] = bad
    with pytest.raises(ValueError):
        ingest(tmp_path, appendages={"fin": fin})
    assert not (tmp_path / "fin.stl").exists()
    assert not (tmp_path / "hull.stl").exists()


def test_appendage_masked_or_ragged_coordinates_are_refused(tmp_path: Path) -> None:
    masked = np.ma.masked_array(np.array(FIN), mask=np.zeros((12, 3, 3), bool))
    masked.mask[0, 0, 0] = True
    with pytest.raises(ValueError):
        ingest(tmp_path, appendages={"fin": masked})
    ragged = [tri for tri in FIN[:-1]] + [((0.0, 0.0), (1.0, 0.0, 0.0), (0.0, 1.0, 0.0))]
    with pytest.raises(ValueError):
        ingest(tmp_path, appendages={"fin": ragged})
    assert not (tmp_path / "hull.stl").exists()


def test_appendage_int32_coordinates_match_float_ones(tmp_path: Path) -> None:
    fin = closed_box((-1, 1), (-1, 1), (1, 3))
    as_int32 = np.array(fin, dtype=np.int32)
    got = ingest(tmp_path / "i", appendages={"fin": as_int32}).to_dict()
    want = ingest(tmp_path / "f", appendages={"fin": fin}).to_dict()
    assert _region(got, "fin") == _region(want, "fin")
    # Outside the hull (x < 0): the -x face 4 m², the two y faces 2 m² each
    # and the bottom 2 m², 10 m² in all. The top lies in the waterplane z = 3.
    assert _region(got, "fin")["wetted_area_external_m2"] == pytest.approx(10)


def test_the_hull_cap_is_not_applied_to_the_appendages(tmp_path: Path) -> None:
    """Capping is a HULL step.

    The hull surface stops at deck level and its openings are lidded. An
    appendage is already closed, so a cap there would either do nothing or
    lid an opening that is not an opening.
    """
    open_top = [t for t in HULL if not _is_top(t, 4.0)]
    manifest = ingest_triangles(
        open_top,
        tmp_path,
        units_in="m",
        forward="+x",
        draft_m=DRAFT,
        cap_open_boundaries=True,
        appendages={"fin": FIN},
    )
    data = manifest.to_dict()
    assert data["provenance"]["capped"] is True
    fin = _region(data, "fin")
    # The cap added triangles to the hull only: the fin is the box it was.
    assert fin["n_triangles"] == len(FIN)


def _is_top(tri: Tri, z: float) -> bool:
    return all(abs(p[2] - z) < 1e-12 for p in tri)


# --------------------------------------------------------------------------- #
#  Placement
# --------------------------------------------------------------------------- #

def test_appendages_are_placed_by_the_hulls_transform_not_their_own(
    tmp_path: Path,
) -> None:
    """The rudder moves with the hull, and by the hull's decision.

    The hull here is ingested from MILLIMETRES and translated onto the aft
    perpendicular and the keel. If the appendage inferred its own units it
    would be 1000x too large; if it found its own origin its keel would sit on
    z = 0 instead of 1 m above the hull's.
    """
    mm = lambda tris: [  # noqa: E731
        tuple(tuple(c * 1000.0 for c in p) for p in tri) for tri in tris
    ]
    manifest = ingest_triangles(
        mm(HULL),
        tmp_path,
        units_in="mm",
        forward="+x",
        draft_m=DRAFT,
        appendages={"fin": mm(FIN)},
    )
    fin = _region(manifest.to_dict(), "fin")
    assert fin["bbox_min_m"] == pytest.approx([-1.0, -0.5, 1.0])
    assert fin["bbox_max_m"] == pytest.approx([1.0, 0.5, 3.0])


def test_the_transform_is_recorded_and_reproduces_the_placement() -> None:
    """``HullTransform`` is the placement, not a description of it."""
    transform = HullTransform(
        scale_to_m=0.001, forward="+x", offset=(-2.0, 0.0, 1.0)
    )
    placed = transform.apply(
        [((1000.0, 0.0, 0.0), (2000.0, 0.0, 0.0), (1000.0, 1000.0, 0.0))]
    )
    assert placed[0][0] == pytest.approx((-1.0, 0.0, 1.0))
    assert placed[0][1] == pytest.approx((0.0, 0.0, 1.0))
    assert transform.to_dict()["offset_m"] == [-2.0, 0.0, 1.0]


def test_an_appendage_that_reuses_the_hull_name_is_refused(tmp_path: Path) -> None:
    """Two regions writing one STL means the second silently wins."""
    with pytest.raises(ValueError, match="collides"):
        ingest(tmp_path, appendages={"hull": FIN})


# --------------------------------------------------------------------------- #
#  The wetted-area double count
# --------------------------------------------------------------------------- #

def test_the_union_area_is_reported_below_the_naive_sum(tmp_path: Path) -> None:
    """The sum double-counts, and the manifest says so in numbers.

    The fin pierces the hull's aft face at x = 0. Below the waterline:

      * the half of the fin at x > 0 is INSIDE the hull -> not wetted, and
      * the patch of the hull's x = 0 face inside the fin -> not wetted.

    Both are computable in closed form for boxes, which is why boxes are the
    fixture. The union's external area must land below the sum by exactly
    those two patches.
    """
    data = ingest(tmp_path, appendages={"fin": FIN}).to_dict()
    union = data["regions"]["union"]

    # Fin: a 2 x 1 x 2 box whose top sits exactly at the waterline, so all six
    # faces except the cap are wet; the x > 0 half of it is inside the hull.
    fin = _region(data, "fin")
    assert fin["wetted_area_m2"] == pytest.approx(fin_wetted_area(), rel=1e-9)
    assert fin["wetted_area_occluded_m2"] == pytest.approx(
        fin_occluded_area(), abs=1e-6
    )
    # Hull: the 1 x 2 window of its aft face that the fin encloses. The hull's
    # aft face is TWO triangles spanning 6 x 4 m, so the window is resolved by
    # subdivision and the answer is an estimate -- which is why the module
    # publishes an error bar. The estimate must lie inside it.
    hull = _region(data, "hull")
    assert hull["wetted_area_occluded_m2"] == pytest.approx(
        2.0, abs=hull["wetted_area_undecided_m2"]
    )

    assert union["wetted_surface_naive_sum_m2"] > union[
        "wetted_surface_external_m2"
    ]
    assert union["double_counted_m2"] == pytest.approx(
        fin_occluded_area() + 2.0,
        abs=union["wetted_surface_external_uncertainty_m2"],
    )
    assert "UPPER BOUND" in union["accounting"]


def test_the_error_bar_shrinks_and_the_estimate_converges(tmp_path: Path) -> None:
    """The uncertainty is a real bound, not decoration.

    The hull's aft face is two big triangles hiding a 2 m2 window. Deeper
    subdivision has to walk the estimate toward the closed-form answer AND
    shrink the band it is quoted with; if it did not, the band would be
    telling the reader nothing.
    """
    errors = []
    bands = []
    for depth in (1, 3, 5):
        data = ingest_triangles(
            HULL,
            tmp_path / f"d{depth}",
            units_in="m",
            forward="+x",
            draft_m=DRAFT,
            appendages={"fin": FIN},
            subdivision_depth=depth,
        ).to_dict()
        hull = _region(data, "hull")
        errors.append(abs(hull["wetted_area_occluded_m2"] - 2.0))
        bands.append(hull["wetted_area_undecided_m2"])
        assert errors[-1] <= bands[-1] + 1e-9, f"depth {depth} escaped its band"

    assert bands[0] > bands[1] > bands[2]
    assert errors[-1] < errors[0]


def fin_wetted_area() -> float:
    """Sides and bottom of a 2 by 1 by 2 box, excluding the top at z = 3."""
    return 2 * (1.0 * 2.0) + 2 * (2.0 * 2.0) + (2.0 * 1.0)


def fin_occluded_area() -> float:
    """The half at x > 0, inside the hull: the +x end, and half of the three
    wet faces that span x."""
    return (1.0 * 2.0) + 2 * (1.0 * 2.0) + (1.0 * 1.0)


def test_the_reported_union_area_is_never_the_sum(tmp_path: Path) -> None:
    """A regression guard on the one shortcut that would be invisible.

    Aref is a denominator. Summing inflates it, every coefficient comes back
    low by exactly that inflation, and the case converges perfectly.
    """
    data = ingest(tmp_path, appendages={"fin": FIN}).to_dict()
    union = data["regions"]["union"]
    per_region = [r["wetted_area_m2"] for r in data["regions"]["regions"]]
    assert union["wetted_surface_naive_sum_m2"] == pytest.approx(sum(per_region))
    assert union["wetted_surface_external_m2"] < sum(per_region)


def test_disjoint_bodies_are_not_double_counted_either(tmp_path: Path) -> None:
    """Nothing is subtracted when nothing overlaps.

    The correction must be a measurement, not a fudge factor: an appendage
    that touches nothing has to come through at its full area.
    """
    far = closed_box((5.0, 6.0), (-0.5, 0.5), (0.5, 1.5))
    inside_hull = ingest(tmp_path, appendages={"pod": far}).to_dict()
    pod = _region(inside_hull, "pod")
    # Fully inside the hull, so entirely occluded -- the honest answer.
    assert pod["wetted_area_external_m2"] == pytest.approx(0.0, abs=1e-6)

    separate = closed_box((30.0, 31.0), (-0.5, 0.5), (0.5, 1.5))
    apart = ingest_triangles(
        HULL,
        tmp_path / "apart",
        units_in="m",
        forward="+x",
        draft_m=DRAFT,
        appendages={"pod": separate},
    ).to_dict()
    pod = _region(apart, "pod")
    assert pod["wetted_area_occluded_m2"] == pytest.approx(0.0, abs=1e-9)
    assert pod["wetted_area_external_m2"] == pytest.approx(
        pod["wetted_area_m2"], rel=1e-9
    )


def test_containment_is_a_parity_test_that_survives_a_grazing_ray() -> None:
    """The point-in-solid test is the primitive everything else rests on.

    A ray that grazes an edge is counted once, twice or not at all, and the
    parity answer flips. Points are placed ON the grid lines of the box's own
    vertices to hit that case deliberately.
    """
    index = SolidIndex(closed_box((0.0, 2.0), (0.0, 2.0), (0.0, 2.0)))
    assert index.contains((1.0, 1.0, 1.0))
    assert index.contains((0.5, 0.0 + 1e-9, 1.0)) in (True, False)  # boundary
    assert not index.contains((3.0, 1.0, 1.0))
    assert not index.contains((-1.0, 1.0, 1.0))
    assert not index.contains((1.0, 1.0, 5.0))
    # A ray fired exactly along a face plane: y = 2 is the box's own face.
    assert not index.contains((1.0, 3.0, 2.0))


def test_classify_falls_back_to_the_plain_area_with_no_other_regions() -> None:
    """The single-region path must cost nothing and change nothing."""
    box = closed_box((0.0, 1.0), (0.0, 1.0), (0.0, 1.0))
    split = classify_wetted_area(box, 1.0, [])
    assert split.total_m2 == pytest.approx(5.0)
    assert split.external_m2 == pytest.approx(5.0)
    assert split.occluded_m2 == 0.0
    assert split.undecided_m2 == 0.0


# --------------------------------------------------------------------------- #
#  The centreplane cut
# --------------------------------------------------------------------------- #

def test_a_straddling_appendage_is_cut_cleanly(tmp_path: Path) -> None:
    """The half-domain premise, measured rather than assumed.

    The fin spans y = -0.5 .. +0.5 and the domain stops at y = 0. The half the
    domain keeps has to be a well-defined solid lidded by the plane; if it were
    not, snappy could not tell its inside from its outside and would keep the
    interior as fluid.
    """
    data = ingest(tmp_path, appendages={"fin": FIN}).to_dict()
    for region in data["regions"]["regions"]:
        section = region["centreplane_section"]
        assert section["straddles"] is True, region["name"]
        assert section["cut_is_clean"] is True, region["name"]
        assert section["section_area_m2"] > 0.0
        assert section["volume_closure_error"] < 1e-9, region["name"]
        # Both fixtures are symmetric about y = 0, so the halves must match.
        assert section["volume_symmetry_error"] < 1e-9, region["name"]


def test_the_section_area_and_half_volumes_are_arithmetic() -> None:
    """Checked against closed form: a 2 x 2 x 4 box straddling y = 0."""
    section = plane_section(closed_box((0.0, 2.0), (-1.0, 1.0), (0.0, 4.0)), 0.0)
    assert section.straddles is True
    assert section.clean is True
    assert section.total_volume_m3 == pytest.approx(16.0)
    assert section.kept.volume_m3 == pytest.approx(8.0)
    assert section.discarded.volume_m3 == pytest.approx(8.0)
    # The lid is the 2 x 4 buttock section.
    assert section.kept.lid_area_m2 == pytest.approx(8.0)


def test_the_kept_half_is_the_side_the_domain_keeps() -> None:
    """Which side is kept is not decidable on a symmetric body.

    Every fixture in this suite is symmetric about y = 0, so an inverted clip
    would return the same two volumes and no assertion above would notice. An
    ASYMMETRIC box makes the two halves different numbers, and the domain runs
    from y_side to y = 0, so the kept half is the one at NEGATIVE y.
    """
    lopsided = closed_box((0.0, 1.0), (-3.0, 1.0), (0.0, 1.0))
    section = plane_section(lopsided, 0.0)
    assert section.total_volume_m3 == pytest.approx(4.0)
    assert section.kept.volume_m3 == pytest.approx(3.0)
    assert section.discarded.volume_m3 == pytest.approx(1.0)
    assert section.symmetry_error == pytest.approx(0.5)
    assert section.clean is True


def test_the_plane_being_TANGENT_to_the_surface_is_not_a_defect() -> None:
    """A symmetric foil's leading and trailing edges lie ON the centreplane.

    The plane touches the surface there without crossing it, so an
    intersection-curve test finds loose ends on geometry that is perfectly
    sound -- 6 of them on the real 32,842-triangle client hull, which has zero
    open and zero non-manifold edges. The volume test must be indifferent to
    tangency, because tangency encloses no volume.
    """
    prism = [
        # A wedge whose apex edge lies exactly on y = 0, tangent from below.
        ((0.0, 0.0, 1.0), (1.0, 0.0, 1.0), (1.0, -1.0, 0.0)),
        ((0.0, 0.0, 1.0), (1.0, -1.0, 0.0), (0.0, -1.0, 0.0)),
        ((0.0, 0.0, 1.0), (0.0, -1.0, 0.0), (0.0, -1.0, 1.0)),
        ((0.0, 0.0, 1.0), (0.0, -1.0, 1.0), (1.0, 0.0, 1.0)),
        ((1.0, 0.0, 1.0), (0.0, -1.0, 1.0), (1.0, -1.0, 1.0)),
        ((1.0, 0.0, 1.0), (1.0, -1.0, 1.0), (1.0, -1.0, 0.0)),
        ((0.0, -1.0, 0.0), (1.0, -1.0, 0.0), (1.0, -1.0, 1.0)),
        ((0.0, -1.0, 0.0), (1.0, -1.0, 1.0), (0.0, -1.0, 1.0)),
    ]
    section = plane_section(prism, 0.0)
    assert section.straddles is False, "it touches the plane, it does not cross"
    assert section.clean is True
    assert section.discarded.volume_m3 == pytest.approx(0.0, abs=1e-12)
    assert section.kept.volume_m3 == pytest.approx(section.total_volume_m3)


def test_a_hole_at_the_centreplane_breaks_the_volume_closure() -> None:
    """The check has to FAIL on the geometry it exists to catch.

    If this passed, the whole verification would be a tautology. The three
    divergence-theorem volumes weight a missing patch differently, so a hole
    makes them disagree -- which is the signal.
    """
    torn = [t for t in closed_box((0.0, 2.0), (-1.0, 1.0), (0.0, 4.0))
            if not _touches(t, 0.0)]
    section = plane_section(torn, 0.0)
    assert section.clean is False
    assert section.kept.consistency > 1e-6


def _touches(tri: Tri, y: float) -> bool:
    return min(p[1] for p in tri) <= y <= max(p[1] for p in tri)


def test_the_keep_point_must_be_outside_every_region() -> None:
    """The other half of the premise.

    snappyHexMesh keeps the region reachable from ``locationInMesh``. Inside
    a rudder, it keeps the rudder's interior and deletes the water.
    """
    regions = [("hull", HULL), ("fin", FIN)]
    good = check_symmetry_cut(regions, location_in_mesh=(-50.0, -10.0, 1.0))
    assert good.location_outside_all is True
    assert good.ok is True
    assert good.failures() == []

    bad = check_symmetry_cut(regions, location_in_mesh=(0.0, -0.25, 2.0))
    assert bad.location_outside_all is False
    assert set(bad.location_inside) == {"hull", "fin"}
    assert bad.ok is False
    assert any("locationInMesh" in line for line in bad.failures())


# --------------------------------------------------------------------------- #
#  Submergence across an attitude matrix
# --------------------------------------------------------------------------- #

def test_trim_decides_submergence_not_the_mean_draft() -> None:
    """The clearance is LOCAL, over the appendage's own station.

    Both attitudes below have the same mean draft. One trims bow-down and
    lifts the stern; that is the one that exposes a stern appendage, and a
    check written against the mean draft would report both as submerged.
    """
    stern_fin = closed_box((1.0, 3.0), (-0.5, 0.5), (0.0, 5.0))
    even = Attitude("even_keel", 6.0, 6.0, reference_length_m=20.0)
    bow_down = Attitude("bow_down", 9.0, 3.0, reference_length_m=20.0)
    assert even.draft_mean_m == bow_down.draft_mean_m

    results = {
        r.attitude: r
        for r in check_submergence([("fin", stern_fin)], [even, bow_down])
    }
    assert results["even_keel"].fully_submerged is True
    assert results["bow_down"].fully_submerged is False
    assert results["bow_down"].min_clearance_m < 0.0
    assert results["bow_down"].exposed_area_m2 > 0.0
    assert results["even_keel"].exposed_area_m2 == pytest.approx(0.0, abs=1e-9)


def test_the_report_names_every_exposure_rather_than_returning_a_flag() -> None:
    """A boolean that says "one of eleven failed" is not actionable."""
    stern_fin = closed_box((1.0, 3.0), (-0.5, 0.5), (0.0, 5.0))
    attitudes = [
        Attitude("deep", 8.0, 8.0, reference_length_m=20.0),
        Attitude("shallow", 4.0, 2.0, reference_length_m=20.0),
    ]
    report = submergence_report(check_submergence([("fin", stern_fin)], attitudes))
    assert report["all_fully_submerged"] is False
    assert len(report["exposures"]) == 1
    assert "shallow" in report["exposures"][0]
    assert "fin" in report["exposures"][0]


def test_the_exposed_area_is_measured_on_the_tilted_plane() -> None:
    """Clipping against a tilted plane, not a sheared z-threshold.

    A vertical fin whose top half is out of the water at even keel has a known
    exposed area; shearing the triangles to reuse a horizontal clipper would
    change it by the shear factor.
    """
    fin = closed_box((0.0, 2.0), (-0.5, 0.5), (0.0, 4.0))
    even = Attitude("half_out", 2.0, 2.0, reference_length_m=20.0)
    (result,) = check_submergence([("fin", fin)], [even])
    # Above z = 2: four side strips of height 2 plus the 2 x 1 top face.
    expected = 2 * (2.0 * 2.0) + 2 * (1.0 * 2.0) + (2.0 * 1.0)
    assert result.exposed_area_m2 == pytest.approx(expected, rel=1e-9)


def test_the_water_plane_interpolates_between_the_end_drafts() -> None:
    attitude = Attitude("trimmed", 10.0, 6.0, reference_length_m=100.0)
    assert attitude.waterline_z(0.0) == pytest.approx(6.0)
    assert attitude.waterline_z(100.0) == pytest.approx(10.0)
    assert attitude.waterline_z(50.0) == pytest.approx(8.0)
    assert attitude.trim_m == pytest.approx(4.0)
    assert attitude.draft_mean_m == pytest.approx(8.0)


# --------------------------------------------------------------------------- #
#  Manifest shape
# --------------------------------------------------------------------------- #

def test_the_regions_block_is_valid_json_on_disk(tmp_path: Path) -> None:
    ingest(tmp_path, appendages={"fin": FIN})
    data = json.loads((tmp_path / "hull_manifest.json").read_text())
    assert data["regions"]["n_regions"] == 2
    assert data["regions"]["waterline_z_m"] == pytest.approx(DRAFT)
    assert data["provenance"]["transform"]["forward_axis_in"] == "+x"
    for region in data["regions"]["regions"]:
        assert region["stl_file"].endswith(".stl")
        assert (tmp_path / region["stl_file"]).is_file()


def test_an_appendage_beyond_the_hull_box_is_flagged(tmp_path: Path) -> None:
    """The refinement boxes are derived from the HULL bounding box.

    Something reaching past it is meshed at background resolution where it
    protrudes. The mesher does not complain and the shortfall shows up only as
    a force that is a little wrong for no visible reason.
    """
    tall = closed_box((1.0, 3.0), (-0.5, 0.5), (1.0, 9.0))
    data = ingest(tmp_path, appendages={"mast": tall}).to_dict()
    assert _region(data, "mast")["outside_hull_bbox"] == ["z+"]
    assert any("outside the hull bounding box" in n.lower()
               for n in data["regions"]["union"]["notes"])


def test_an_empty_appendage_is_refused(tmp_path: Path) -> None:
    with pytest.raises(HullIngestError, match="no triangles"):
        ingest(tmp_path, appendages={"fin": []})


def _region(data: Dict[str, object], name: str) -> Dict[str, object]:
    for region in data["regions"]["regions"]:  # type: ignore[index]
        if region["name"] == name:
            return region
    raise AssertionError(f"no region named {name!r}")


# --------------------------------------------------------------------------- #
#  The real file -- opt-in, skipped unless a path is supplied out of band
# --------------------------------------------------------------------------- #
#
# Same gate as ``test_brep_tessellate.py``: client geometry never enters the
# repository, so the committed suite runs on synthetic boxes and this one is
# reached only when someone points it at a real model.

_HULL_3DM = os.environ.get("DIGITALMODEL_3DM_HULL")
_APPENDAGE_LAYERS = os.environ.get("DIGITALMODEL_3DM_APPENDAGE_LAYERS", "")


@pytest.mark.skipif(
    not (_HULL_3DM and _APPENDAGE_LAYERS),
    reason=(
        "set DIGITALMODEL_3DM_HULL and DIGITALMODEL_3DM_APPENDAGE_LAYERS "
        "(name=Layer,name=Layer) to run the multi-region acceptance gate"
    ),
)
def test_real_3dm_appendages_ingest_as_separate_closed_regions(
    tmp_path: Path,
) -> None:
    """The acceptance gate, on a real CAD file with real appendages.

    Asserts the properties that make the design valid rather than any
    particular number: each region closed on its own, the merged soup NOT
    closed (which is why they stay separate), the union area strictly below
    the naive sum, and every region cut cleanly by the centreplane.
    """
    from digitalmodel.naval_architecture.hull_ingest import ingest_3dm
    from digitalmodel.naval_architecture.kcs_geometry import check_surface

    layers = dict(
        pair.split("=", 1) for pair in _APPENDAGE_LAYERS.split(",") if pair
    )
    manifest = ingest_3dm(
        Path(_HULL_3DM),
        tmp_path,
        layers=os.environ.get("DIGITALMODEL_3DM_LAYERS", "Hull").split(","),
        appendage_layers={n: [layer] for n, layer in layers.items()},
        units_in=os.environ.get("DIGITALMODEL_3DM_UNITS") or None,
        draft_m=float(os.environ.get("DIGITALMODEL_3DM_DRAFT", "10.4")),
        cap_open_boundaries=True,
        tessellate_breps=True,
    )
    block = manifest.to_dict()["regions"]
    assert block["n_regions"] == 1 + len(layers)

    soup: List[Tri] = []
    for region in block["regions"]:
        assert region["watertight"] is True, region["name"]
        assert region["centreplane_section"]["cut_is_clean"] is True
        stl = tmp_path / region["stl_file"]
        assert stl.is_file()
        soup.extend(_read_stl(stl))

    # The whole reason they are separate files: merged, they are not a surface.
    assert check_surface(soup).nonmanifold_edge_count > 0
    assert block["union"]["merged_nonmanifold_edge_count"] > 0

    union = block["union"]
    assert union["wetted_surface_external_m2"] < union[
        "wetted_surface_naive_sum_m2"
    ]
    assert union["double_counted_m2"] > 0.0
    assert union["wetted_surface_external_uncertainty_m2"] >= 0.0


def _read_stl(path: Path) -> List[Tri]:
    verts: List[Vec3] = []
    tris: List[Tri] = []
    for line in path.read_text().splitlines():
        line = line.strip()
        if line.startswith("vertex "):
            _, x, y, z = line.split()
            verts.append((float(x), float(y), float(z)))
            if len(verts) == 3:
                tris.append((verts[0], verts[1], verts[2]))
                verts = []
    return tris


@pytest.mark.parametrize("names", [("Hull",), ("./hull",), ("fin", "FIN"), ("../fin",)])
def test_region_paths_checked_before_any_write(tmp_path, names):
    with pytest.raises(ValueError):
        ingest(tmp_path, appendages=dict.fromkeys(names, FIN))
    assert not list(tmp_path.iterdir())


def _prepare(tris, scale=1, offset=(0, 0, 0)):
    from digitalmodel.naval_architecture.hull_regions import prepare_appendage

    return prepare_appendage("fin", tris, scale_to_m=scale, forward="+x",
                             offset=offset, weld_tolerance=1e-6)


def test_coincident_faces_do_not_bound_a_solid():
    tri = FIN[0]
    with pytest.raises(ValueError, match="duplicate"):
        _prepare([tri, tri[::-1]])


def test_flat_tetrahedron_has_zero_volume():
    a, b, c, d = (0, 0, 0), (1, 0, 0), (0, 1, 0), (1, 1, 0)
    with pytest.raises(ValueError, match="volume"):
        _prepare([(a, b, c), (a, d, b), (a, c, d), (b, d, c)])


@pytest.mark.parametrize("change", [dict(scale=-1), dict(offset=(0, float("nan"), 0))])
def test_invalid_placement_refused(change):
    with pytest.raises(ValueError):
        _prepare(FIN, **change)


@pytest.mark.parametrize("scale", [1e-4, 1, 1e4])
def test_tilted_flat_appendage_at_different_scales(scale):
    # A solid box survives scaling, even at 4e-12 m³.
    assert _prepare(FIN, scale=scale).watertight
    # All four vertices satisfy z = x + y. Flux summation can leave residue.
    a, b, c, d = (0, 0, 0), (1, 0, 1), (0, 1, 1), (1, 1, 2)
    with pytest.raises(ValueError, match="volume"):
        _prepare([(a, b, c), (a, d, b), (a, c, d), (b, d, c)], scale=scale)


@pytest.mark.parametrize("height", [2.0, math.nextafter(2.0, 3.0)])
def test_ingest_refuses_unresolved_appendage_volume(tmp_path, height):
    # A single representable step out of plane gives only ulp(2) / 6 m³.
    a, b, c = (0, 0, 0), (1, 0, 1), (0, 1, 1)
    d = (1, 1, height)
    fin = [(a, b, c), (a, d, b), (a, c, d), (b, d, c)]
    with pytest.raises(ValueError, match="volume"):
        ingest(tmp_path, appendages={"fin": fin})
    assert not (tmp_path / "fin.stl").exists()


def test_millimetre_conversion_cannot_give_a_plane_volume(tmp_path):
    # z = 2010 + (x + y) / 100 in mm. Raising d by 1 mm gives a
    # determinant of 1000 × 1000 × 1 mm³, hence 1/6000 m³ of volume.
    from digitalmodel.naval_architecture.kcs_geometry import enclosed_volume

    a, b = (-1000, 0, 2000), (0, 0, 2010)
    c, d = (-1000, 1000, 2010), (0, 1000, 2021)
    faces = np.array([(a, b, c), (a, d, b), (a, c, d), (b, d, c)], dtype=np.int32)
    solid = _prepare(faces, scale=0.001)
    assert enclosed_volume(solid.triangles, DRAFT) == pytest.approx(1 / 6000)
    faces[faces[:, :, 2] == 2021, 2] = 2020
    with pytest.raises(ValueError, match="volume"):
        ingest_triangles(np.array(HULL) * 1000, tmp_path, units_in="mm",
                         forward="+x", draft_m=DRAFT, appendages={"fin": faces})
    assert not (tmp_path / "fin.stl").exists()


def test_solid_cannot_hide_a_separate_flat_component(tmp_path):
    a, b = (-1, 1, 1), (0, 1, 1)
    c, d = (-1, 2, 1), (0, 2, 1)
    flat = [(a, b, c), (a, d, b), (a, c, d), (b, d, c)]
    with pytest.raises(ValueError, match="volume"):
        ingest(tmp_path, appendages={"fin": FIN + flat})
    assert not (tmp_path / "fin.stl").exists()


@pytest.mark.parametrize("inner_first", [False, True])
def test_nested_appendage_shells_are_refused(tmp_path, inner_first):
    # The cavity subtracts 1 × 0.5 × 1 from 2 × 1 × 2, leaving 3.5 m³.
    inner = closed_box((-0.5, 0.5), (-0.25, 0.25), (1.5, 2.5))
    cavity = [tri[::-1] for tri in inner]
    faces = cavity + FIN if inner_first else FIN + cavity
    with pytest.raises(ValueError, match="nested"):
        ingest(tmp_path, appendages={"fin": faces})
    assert not (tmp_path / "fin.stl").exists()


def test_unwelded_seam_cannot_close_by_rounding(tmp_path):
    # Both versions of a lie in z = x + y + 2, but they are distinct.
    a, b = (-1, 0, 1), (0, 0, 2)
    c, d = (-1, 1, 2), (0, 1, 3)
    a1 = (-1 + 1e-10, 0, 1 + 1e-10)
    faces = [(a1, b, c), (a, d, b), (a, c, d), (b, d, c)]
    with pytest.raises(NotWatertightError, match="seam"):
        ingest(tmp_path, appendages={"fin": faces}, weld_tolerance=np.int32(0))
    assert not (tmp_path / "fin.stl").exists()


def test_appendage_requires_a_complete_height_column():
    missing = np.ma.array(FIN, mask=False)
    missing[:, :, 2] = np.ma.masked
    with pytest.raises((TypeError, ValueError)):
        _prepare(missing)


def test_render_mesh_precision_cannot_give_a_plane_volume(tmp_path):
    # Float32 storage of z = 2.1 + 0.1(x+y) leaves a determinant of
    # 2**-22 m³. Rhino returns the stored coordinates as Python floats.
    a, b = (-1, 0, 2), (0, 0, 2.1)
    c, d = (-1, 1, 2.1), (0, 1, 2.2)
    raw = np.array([(a, b, c), (a, d, b), (a, c, d), (b, d, c)], dtype=np.float32)
    faces = [tuple(map(tuple, tri)) for tri in raw.tolist()]
    with pytest.raises(ValueError, match="volume"):
        ingest(tmp_path, appendages={"fin": faces})
    assert not (tmp_path / "fin.stl").exists()


def test_two_solids_with_opposite_winding_add_their_volumes():
    from digitalmodel.naval_architecture.kcs_geometry import enclosed_volume

    other = closed_box((-1, 1), (1, 2), (1, 3))
    faces = [face for pair in zip(FIN, [tri[::-1] for tri in other]) for face in pair]
    region = _prepare(faces)
    # Each box is 2 × 1 × 2 m. A single global flip leaves one inside out.
    assert enclosed_volume(region.triangles, DRAFT) == pytest.approx(8)


@pytest.mark.parametrize("alias", ["hull.stl", "boss.stl", "hull_manifest.json"])
def test_hard_linked_outputs_are_refused_before_writing(tmp_path, alias):
    target = tmp_path / alias
    target.write_text("original")
    os.link(target, tmp_path / "fin.stl")
    with pytest.raises(ValueError, match="collides"):
        ingest(tmp_path, appendages={"fin": FIN, "boss": FIN})
    assert target.read_text() == "original"
    assert set(tmp_path.iterdir()) == {target, tmp_path / "fin.stl"}


def test_dangling_link_to_future_hull_is_refused(tmp_path):
    (tmp_path / "fin.stl").symlink_to("hull.stl")
    with pytest.raises(ValueError, match="collides"):
        ingest(tmp_path, appendages={"fin": FIN})
    assert not (tmp_path / "hull.stl").exists()


def test_region_writer_checks_existing_identities(tmp_path):
    from dataclasses import replace

    from digitalmodel.naval_architecture.hull_regions import write_region_stls

    fin = _prepare(FIN)
    boss = replace(fin, name="boss")
    target = tmp_path / "boss.stl"
    target.write_text("original")
    os.link(target, tmp_path / "fin.stl")
    with pytest.raises(ValueError, match="collides"):
        write_region_stls([fin, boss], tmp_path)
    assert target.read_text() == "original"


def test_region_coordinates_and_controls_are_checked_before_conversion(tmp_path):
    from digitalmodel.naval_architecture.hull_regions import prepare_appendage

    options = dict(scale_to_m=np.int32(1), forward="+x", offset=(0, 0, 0),
                   weld_tolerance=np.int32(0))
    assert prepare_appendage("fin", FIN, **options).watertight
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad"):
        broken = [((*FIN[0][0][:2], bad), *FIN[0][1:]), *FIN[1:]]
        with pytest.raises((TypeError, ValueError)):
            _prepare(broken)
        with pytest.raises((TypeError, ValueError)):
            prepare_appendage("fin", FIN, **{**options, "weld_tolerance": bad})
    for bad in (True, np.bool_(True), np.timedelta64(1, "s"), np.nan, 1.5):
        with pytest.raises((TypeError, ValueError)):
            ingest(tmp_path, appendages={"fin": FIN}, subdivision_depth=bad)
    with pytest.raises((TypeError, ValueError)):
        ingest(tmp_path, force="false")
    with pytest.raises((TypeError, ValueError)):
        ingest_triangles(HULL, tmp_path, units_in="m", forward="+x", draft_m=True)


@pytest.mark.parametrize("route", ["hull", "appendage", "writer"])
def test_masked_vertex_in_a_triangle_sequence_is_refused(tmp_path, route):
    from dataclasses import replace

    from digitalmodel.naval_architecture.hull_regions import write_region_stls

    tris = HULL if route == "hull" else FIN
    vertex = np.ma.array(tris[0][0], mask=[True, False, False])
    broken = [(vertex, *tris[0][1:]), *tris[1:]]
    with pytest.raises(ValueError, match="finite"):
        if route == "hull":
            ingest_triangles(broken, tmp_path, forward="+x", units_in="m")
        elif route == "appendage":
            _prepare(broken)
        else:
            write_region_stls([replace(_prepare(FIN), triangles=broken)], tmp_path)
    assert not list(tmp_path.iterdir())
