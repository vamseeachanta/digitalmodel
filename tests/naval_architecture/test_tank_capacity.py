# ABOUTME: Validation of tank capacity tables from geometry (#4929): rectangular tank analytic
# ABOUTME: volume, centroid and free-surface moment upright, heeled and trimmed; tank_gauging export
"""Known-answer cases for :mod:`digitalmodel.naval_architecture.tank_capacity`.

Rectangular tank l x b x H with bottom at z0 (synthetic dimensions):

* upright: V = l b h, VCG = z0 + h/2, i_t = l b^3 / 12, i_l = b l^3 / 12; pressed full and
  empty rows have no free surface (USNA EN400, Summer 2020, sec. 4.8.3.1, as in
  :mod:`tank_gauging.free_surface`);
* heeled by phi with the surface spanning the full breadth (no roof or bottom contact): with
  the sounding at the plan centre V = l b h, i_t = l (b / cos phi)^3 / 12, and the liquid
  centroid moves by y = -b^2 tan(phi) / (12 h), z = b^2 tan^2(phi) / (24 h) (wedge geometry);
  trim by the head moves it forward by l^2 tan(theta) / (12 h);
* the wall-sided free-surface heeling moment of a fixed volume is
  rho l b^3 / 12 sin(phi) (1 + tan^2(phi) / 2) (e.g. Rawson & Tupper, Basic Ship Theory,
  5th ed., ch. 4).
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.naval_architecture import compartment_flooding as cf
from digitalmodel.naval_architecture import heeled_hydrostatics as hh
from digitalmodel.naval_architecture import tank_capacity as tc
from digitalmodel.naval_architecture.mesh_hydrostatics import (MeshContractError, TriMesh,
                                                               wigley_mesh)
from digitalmodel.naval_architecture.tank_gauging import (CalibrationTable,
                                                          rectangular_free_surface_moment_kg_m)

LT, BT, HT, X0, Z0 = 8.0, 6.0, 4.0, 10.0, 1.0      # tank 8 x 6 x 4 m, aft end x = 10, bottom 1


@pytest.fixture(scope="module")
def tank():
    return cf.box_body((X0, X0 + LT), (-BT / 2, BT / 2), (Z0, Z0 + HT))


def test_upright_table_matches_analytic(tank):
    tab = tc.capacity_table(tank, step_m=0.25, x_ap=2.0)
    assert len(tab.rows) == 17 and tab.reference_height_m == HT
    assert tab.capacity_m3 == pytest.approx(LT * BT * HT, rel=1e-12)
    for r in tab.rows:
        h = r.sounding_m
        assert r.ullage_m == pytest.approx(HT - h, abs=1e-12)
        assert r.volume_m3 == pytest.approx(LT * BT * h, abs=1e-9)
        if 0.0 < h < HT:
            assert r.vcg_m == pytest.approx(Z0 + h / 2, rel=1e-12)
            assert r.lcg_m == pytest.approx(X0 + LT / 2 - 2.0, rel=1e-12)
            assert r.tcg_m == pytest.approx(0.0, abs=1e-12)
            assert r.i_t_m4 == pytest.approx(LT * BT**3 / 12, rel=1e-12)
            assert r.i_l_m4 == pytest.approx(BT * LT**3 / 12, rel=1e-12)
            # same value as the tank_gauging rectangular free-surface moment (kg m / 1000)
            assert r.fsm_t_m(1.025) == pytest.approx(
                rectangular_free_surface_moment_kg_m(LT, BT, 1025.0, fill_state="slack") / 1e3,
                rel=1e-12)
    assert tab.rows[0].volume_m3 == 0.0 and tab.rows[0].vcg_m is None
    assert tab.rows[-1].i_t_m4 == 0.0                    # pressed full: no free surface


@pytest.mark.parametrize("heel", [5.0, 10.0, -15.0])
def test_heeled_table_matches_wedge_geometry(tank, heel):
    phi = math.radians(heel)
    rise = 0.5 * BT * abs(math.tan(phi))
    soundings = [s for s in (1.0, 1.5, 2.0, 2.5, 3.0) if rise < s < HT - rise]
    tab = tc.capacity_table(tank, soundings, heel_deg=heel)
    assert tab.heel_deg == pytest.approx(heel)
    for r in tab.rows:
        h = r.sounding_m
        assert r.volume_m3 == pytest.approx(LT * BT * h, rel=1e-12)
        assert r.i_t_m4 == pytest.approx(LT * (BT / math.cos(phi)) ** 3 / 12, rel=1e-10)
        assert r.tcg_m == pytest.approx(-BT**2 * math.tan(phi) / (12 * h), abs=1e-10)
        assert r.vcg_m == pytest.approx(Z0 + h / 2 + BT**2 * math.tan(phi) ** 2 / (24 * h),
                                        abs=1e-10)


def test_trimmed_table_moves_liquid_forward(tank):
    th = math.radians(1.5)
    tab = tc.capacity_table(tank, [1.0, 2.0, 3.0], trim_angle_deg=1.5)
    for r in tab.rows:
        h = r.sounding_m
        assert r.volume_m3 == pytest.approx(LT * BT * h, rel=1e-12)
        assert r.lcg_m == pytest.approx(X0 + LT / 2 + LT**2 * math.tan(th) / (12 * h),
                                        abs=1e-10)
        assert r.i_l_m4 == pytest.approx(BT * (LT / math.cos(th)) ** 3 / 12, rel=1e-10)


@pytest.mark.parametrize("heel", [1.0, 10.0, 20.0, 30.0])
def test_free_surface_moment_at_heel_wall_sided(tank, heel):
    h = 2.0
    res = tc.free_surface_moment_at_heel(tank, LT * BT * h, heel, density_t_m3=1.025)
    phi = math.radians(heel)
    assert 0.5 * BT * math.tan(phi) < h                  # surface stays wall-sided
    fsm0 = 1.025 * LT * BT**3 / 12
    assert res.effective_fsm_t_m == pytest.approx(fsm0 * (1 + math.tan(phi) ** 2 / 2), rel=1e-10)
    assert res.moment_t_m == pytest.approx(res.effective_fsm_t_m * math.sin(phi), rel=1e-12)
    assert res.i_t_m4 == pytest.approx(LT * (BT / math.cos(phi)) ** 3 / 12, rel=1e-10)


@pytest.mark.parametrize("kind", ["sounding", "ullage"])
def test_calibration_export_round_trip(tank, tmp_path, kind):
    tab = tc.capacity_table(tank, step_m=0.5)
    cal = tab.calibration_table(kind)
    assert cal.reading_kind == kind
    csv_path = tab.write_calibration(tmp_path / "t.csv", kind)
    yaml_path = tab.write_calibration(tmp_path / "t.yaml", kind)
    for back in (CalibrationTable.from_csv(csv_path, reading_kind=kind, reference_height_m=HT),
                 CalibrationTable.from_yaml(yaml_path)):
        assert back.points == cal.points
        reading = 1.3 if kind == "sounding" else HT - 1.3
        assert back.volume_at(reading) == pytest.approx(LT * BT * 1.3, rel=1e-12)
    full = tab.write_csv(tmp_path / "full.csv").read_text().splitlines()
    assert full[0].startswith("# tank") and full[1].startswith("sounding_m,ullage_m,volume_m3")
    assert len(full) == 2 + len(tab.rows)


def test_calibration_drops_repeated_empty_and_full_rows(tank):
    # datum 0.5 m below the tank bottom, reference 0.5 m above its top: soundings 0-0.5 m are
    # empty and 4.5-5.0 m full; the calibration keeps the last empty and the first full row
    tab = tc.capacity_table(tank, step_m=0.25, datum_z_m=Z0 - 0.5, reference_height_m=HT + 1.0)
    vols = [r.volume_m3 for r in tab.rows]
    assert vols[:3] == [0.0, 0.0, 0.0]
    assert vols[-3:] == pytest.approx([LT * BT * HT] * 3, rel=1e-12)
    cal = tab.calibration_table()
    assert cal.points[0] == (0.5, 0.0)
    assert cal.depths[-1] == pytest.approx(4.5) and cal.volumes[-1] == pytest.approx(LT * BT * HT)
    assert all(b > a for a, b in zip(cal.volumes, cal.volumes[1:]))
    assert cal.volume_at(1.5) == pytest.approx(LT * BT * 1.0, rel=1e-12)


def test_hull_shaped_tank_against_hull_sections():
    v, f = wigley_mesh(50.0, 5.0, 3.125, depth=5.0, nx=30, nz=12)
    hull = TriMesh(v, f, units="m", axes=("forward", "port", "up"))
    tank = cf.hull_trimmed_box(hull, z=(0.0, 2.0))
    tab = tc.capacity_table(tank, [0.5, 1.0, 1.5, 2.0], permeability=0.98)
    for r in tab.rows[:-1]:
        sec = hh.section_at(hull, [0.0, 0.0, 1.0], r.sounding_m)
        assert r.volume_m3 == pytest.approx(0.98 * sec.volume_m3, rel=1e-10)
        assert r.vcg_m == pytest.approx(sec.buoyancy_centre[2], rel=1e-10)
        assert r.i_t_m4 == pytest.approx(0.98 * sec.waterplane.i_trans_m4, rel=1e-10)
    assert tab.rows[-1].volume_m3 == pytest.approx(0.98 * tank.volume_m3, rel=1e-10)


def test_refusals(tank, tmp_path):
    with pytest.raises(MeshContractError, match="soundings"):
        tc.capacity_table(tank, [0.0, 5.0])
    with pytest.raises(MeshContractError, match="heel_deg"):
        tc.capacity_table(tank, heel_deg=90.0)
    with pytest.raises(MeshContractError, match="permeability"):
        tc.capacity_table(tank, permeability=1.2)
    with pytest.raises(MeshContractError, match="between empty and full"):
        tc.free_surface_moment_at_heel(tank, LT * BT * HT, 10.0, density_t_m3=1.0)
    with pytest.raises(ValueError, match="must end in"):
        tc.capacity_table(tank).write_calibration(tmp_path / "t.txt")
