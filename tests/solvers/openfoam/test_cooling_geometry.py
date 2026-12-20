"""Parametric cooling geometry: volumes and wetted areas against hand values (issue 4829)."""

from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.solvers.openfoam import cooling_geometry as cg

MM2, MM3 = 1e-6, 1e-9


def test_qu_mudawar_block_volumes_and_areas() -> None:
    asm = cg.qu_mudawar_2002()
    # Hand values, mm. W = 21 x 0.231 + 22 x 0.236 = 10.043; L = 44.764
    # copper = L W (5.637 + 0.713) - 21 x 0.231 x 0.713 L - 3 x 1.6 x W x 3.175 = 2546.853
    # water = 21 x 0.231 x 0.713 x L = 154.828; cover = L W 12.7 = 5709.474
    rep = cg.check_assembly(
        asm,
        {"copper": 2546.853 * MM3, "water": 154.828 * MM3, "cover": 5709.474 * MM3},
        rel_tol=1e-6,
    )
    water = rep["water"].patch_areas_m2
    # wetted copper = 21 L (2 x 0.713 + 0.231) = 1557.653; channel tops under the cover = 21 x 0.231 x L = 217.150
    assert water["water_to_copper"] == pytest.approx(1557.653 * MM2, rel=1e-6)
    assert water["water_to_cover"] == pytest.approx(217.150 * MM2, rel=1e-6)
    assert water["inlet"] == pytest.approx(21 * 0.231 * 0.713 * MM2, rel=1e-9)
    assert water["outlet"] == pytest.approx(water["inlet"], rel=1e-12)
    assert rep["copper"].patch_areas_m2["heated"] == pytest.approx(
        (44.764 - 3 * 1.6) * 10.043 * MM2, rel=1e-9
    )
    assert rep["copper"].thickness_min_m == pytest.approx(
        0.236e-3, rel=1e-9
    )  # channel wall
    assert rep["copper"].gap_min_m == pytest.approx(0.231e-3, rel=1e-9)  # channel width
    assert all(r.closed for r in rep.values())


def test_ventola_heat_sink_volume_and_wetted_area() -> None:
    asm = cg.ventola_2016()
    # Hand values, mm: base 57.2 x 41.4 x 8.4 = 19891.872; fins 14 x 57.2 x 1.0 x 21.8 = 17457.44; total 37349.312
    rep = cg.check_assembly(asm, {"sink": 37349.312 * MM3}, rel_tol=1e-9)
    # Wetted: base top 57.2 x 41.4 - 14 x 57.2 x 1.0 = 1567.28;
    # fins 14 (2 x 21.8 x 57.2 + 57.2 x 1.0 + 2 x 21.8 x 1.0) = 36326.08; total 37893.36
    assert rep["sink"].patch_areas_m2["sink_to_air"] == pytest.approx(
        37893.36 * MM2, rel=1e-9
    )
    assert rep["sink"].patch_areas_m2["heated"] == pytest.approx(
        1.555e-4, rel=1e-9
    )  # 1.555 cm2
    assert rep["sink"].thickness_min_m == pytest.approx(1.0e-3, rel=1e-9)
    assert rep["sink"].gap_min_m == pytest.approx(
        (41.4 - 14) / 13 * 1e-3, rel=1e-9
    )  # 2.108 mm
    air = rep["air"].patch_areas_m2
    assert air["inlet"] == pytest.approx(74.7 * 130.7 * MM2, rel=1e-9)
    assert air["air_to_sink"] == pytest.approx(
        rep["sink"].patch_areas_m2["sink_to_air"], rel=1e-12
    )


def test_ventola_half_model_has_symmetry_and_half_the_volume() -> None:
    rep = cg.check_assembly(
        cg.ventola_2016(half=True), {"sink": 37349.312 / 2 * MM3}, rel_tol=1e-9
    )
    assert rep["sink"].patch_areas_m2["heated"] == pytest.approx(1.555e-4 / 2, rel=1e-9)
    assert (
        rep["air"].patch_areas_m2["symmetry"] > 0
        and rep["sink"].patch_areas_m2["symmetry"] > 0
    )


def test_millimetre_input_is_refused() -> None:
    asm = cg.straight_fin_cold_plate(
        n_channels=2,
        channel_width=0.231,
        wall_width=0.236,
        channel_height=0.713,
        base_height=5.637,
        length=44.764,
    )
    with pytest.raises(cg.GeometryError, match="in metres"):
        cg.check_assembly(asm)


def test_wrong_closed_form_volume_is_refused() -> None:
    with pytest.raises(cg.GeometryError, match="differs"):
        cg.check_assembly(cg.ventola_2016(), {"sink": 3.8e-5})


def test_rack_row_names_and_volume() -> None:
    asm = cg.rack_row(
        n_racks=3,
        rack_width=0.6,
        rack_depth=1.2,
        rack_height=2.0,
        room_length=4.0,
        room_depth=4.0,
        room_height=3.0,
        row_x0=0.5,
        row_y0=1.0,
        gap=0.1,
    )
    rep = cg.check_assembly(asm, {"air": 4 * 4 * 3 - 3 * 0.6 * 1.2 * 2.0})
    areas = rep["air"].patch_areas_m2
    for n in (1, 2, 3):
        assert areas[f"rack{n:02d}_outlet"] == pytest.approx(0.6 * 2.0)
        assert areas[f"rack{n:02d}_inlet"] == pytest.approx(0.6 * 2.0)
        assert areas[f"rack{n:02d}_wall"] == pytest.approx(
            2 * 1.2 * 2.0 + 0.6 * 1.2
        )  # sides and top
    assert rep["air"].thickness_min_m == pytest.approx(0.1)  # air between racks
    assert rep["air"].gap_min_m == pytest.approx(
        0.6
    )  # one rack width separates two air columns


@pytest.mark.parametrize("containment", [False, True])
def test_data_hall_regions_tiles_and_containment(containment: bool) -> None:
    kw = dict(
        hall_length=10.0,
        hall_width=8.0,
        hall_height=3.0,
        plenum_height=0.6,
        floor_thickness=0.05,
        racks_per_row=5,
        rack_width=0.6,
        rack_depth=1.2,
        rack_height=2.0,
        cold_aisle=1.2,
        row_x0=2.0,
        pair_y0=2.0,
        containment=containment,
        panel_thickness=0.02,
    )
    rep = cg.check_assembly(cg.data_hall(**kw))
    tiles = 5 * 0.6 * 1.2
    assert rep["plenum"].patch_areas_m2["plenum_to_room"] == pytest.approx(tiles)
    assert rep["plenum"].patch_areas_m2["inlet"] == pytest.approx(8.0 * 0.6)
    assert rep["room"].patch_areas_m2["outlet"] == pytest.approx(10.0 * 8.0)
    room = rep["room"].patch_areas_m2
    assert sum(
        v for k, v in room.items() if k.endswith("_outlet") and k.startswith("rack")
    ) == pytest.approx(10 * 0.6 * 2.0)
    racks = 10 * 0.6 * 1.2 * 2.0
    panels = (
        (3.0 * 3.6 * 0.02 + 2 * 0.02 * 3.6 * 2.02) if containment else 0.0
    )  # roof and doors span 2 x 1.2 + 1.2
    expected = 10 * 8 * 3.0 + tiles * 0.05 - racks - panels
    assert rep["room"].cell_volume_m3 == pytest.approx(expected, rel=1e-9)
    assert ("containment" in room) is containment


def test_stl_output_names_every_patch(tmp_path: Path) -> None:
    paths = cg.write_stl(cg.qu_mudawar_2002(), tmp_path)
    assert sorted(p.name for p in paths) == [
        "qu-mudawar-2002-copper.stl",
        "qu-mudawar-2002-cover.stl",
        "qu-mudawar-2002-water.stl",
    ]
    text = (tmp_path / "qu-mudawar-2002-water.stl").read_text(encoding="ascii")
    solids = {
        line.split()[1] for line in text.splitlines() if line.startswith("solid ")
    }
    assert solids == {"inlet", "outlet", "water_to_copper", "water_to_cover"}
    assert text.count("facet normal") == 2 * len(
        cg.surfaces(cg.qu_mudawar_2002())["water"].quads
    )


def test_open_surface_is_detected() -> None:
    surf = cg.surfaces(cg.ventola_2016())["sink"]
    broken = cg.RegionSurface(surf.region, surf.quads[1:], surf.coords)
    assert cg.is_closed(surf) and not cg.is_closed(broken)


def test_invalid_inputs() -> None:
    with pytest.raises(cg.GeometryError):
        cg.Box((0, 0, 0), (1, 0, 1))
    with pytest.raises(cg.GeometryError, match="slot"):
        cg.straight_fin_cold_plate(
            n_channels=1,
            channel_width=1e-3,
            wall_width=1e-3,
            channel_height=1e-3,
            base_height=1e-3,
            length=1e-2,
            slots=[(5e-3, 1e-3, 2e-3)],
        )
    with pytest.raises(cg.GeometryError, match="fit"):
        cg.plate_fin_heat_sink(
            length=0.05,
            width=0.04,
            base_thickness=0.005,
            n_fins=30,
            fin_height=0.02,
            fin_thickness=0.0015,
            duct_width=0.07,
            duct_height=0.1,
            upstream=0.1,
            downstream=0.1,
        )
