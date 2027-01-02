"""Naval input and geometry regressions with hand-computable references."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.naval_architecture import (
    propeller,
    resistance,
    rudder_stock_torque as stock,
    seakeeping,
    symmetry_cut,
)
from digitalmodel.naval_architecture.compartment_flooding import box_body
from digitalmodel.naval_architecture.hull_regions import PreparedRegion, region_set
from digitalmodel.naval_architecture.kcs_geometry import check_surface
from digitalmodel.naval_architecture.scantlings import check_plate_thickness_pressure
from digitalmodel.naval_architecture.ship_dimensions import validate_vessel_entry
from digitalmodel.naval_architecture.solid_occlusion import (
    SolidIndex,
    classify_wetted_area,
)
from digitalmodel.naval_architecture.submarines import submerged_bg_after_weight_shift
from digitalmodel.naval_architecture.tank_capacity import capacity_table


def triangles(x=(0, 1), y=(0, 1), z=(0, 1)):
    b = box_body(x, y, z)
    return tuple(tuple(tuple(map(float, p)) for p in t) for t in b.vertices[b.faces])


def region(name, x):
    tris = triangles((x, x + 1))
    return PreparedRegion(name, "hull", tris, check_surface(tris))


def test_fractional_coefficient():
    with pytest.raises(ValueError):
        resistance.shaft_horsepower(30000, 70)
    assert resistance.shaft_horsepower(30000, 0.7) == pytest.approx(42857.14, abs=0.01)


def test_reverse_requires_signed_data():
    prop = propeller.FourQuadrantPropeller(4, 0.7, 1, allow_unsourced_estimate=True)
    with pytest.raises(NotImplementedError):
        prop.torque(0, -2, 5)
    prop.load_fourier([0], [0], [-0.1], [0])
    assert prop.torque(0, -2, 5) < 0


def test_coincident_faces():
    with pytest.raises(ValueError):
        region_set([region("A", 0), region("B", 0.5)], 0.5)


def test_duplicate_regions():
    with pytest.raises(ValueError):
        region_set([region("A", 0), region("A", 2)], 0.5)


@pytest.mark.parametrize("z", [math.nan, True])
def test_invalid_waterline(z):
    with pytest.raises(ValueError):
        region_set([region("A", 0)], z)


@pytest.mark.parametrize("bad", [[], [0, -0.1], [math.nan]])
def test_fourier_validation(bad):
    prop = propeller.FourQuadrantPropeller(4, 0.7, 1)
    prop.load_fourier([0, 0], [0, -0.1], [0, 0], [0, 0])
    with pytest.raises(ValueError):
        prop.load_fourier([0], bad, [0], [0])
    assert prop.ct_star(90) == pytest.approx(-0.1)


def test_boolean_propulsion():
    prop = propeller.FourQuadrantPropeller(4, 0.7, 1)
    with pytest.raises(ValueError):
        propeller.ct_star_from_kt(True, 0.5)
    with pytest.raises(ValueError):
        prop.thrust(6, 2, 5, True)
    with pytest.raises(ValueError):
        resistance.resistance_from_coefficient_lbf(False, 10000, 15, 1.99)
    with pytest.raises(ValueError):
        propeller.FourQuadrantPropeller(4, 0.7, True)


def test_four_quadrant_source():
    assert "Roddy, Hess & Faller (2007)" in propeller.__doc__
    assert "10.1179/str.2007.54.3.002" in propeller.__doc__
    assert propeller.ct_star_from_kt(0.2, 0.5) == pytest.approx(0.10013472)


def test_plate_short_side_first():
    with pytest.raises(ValueError):
        check_plate_thickness_pressure(5, 2.2, 0.5, 100, 160)


def test_complex_motion():
    assert seakeeping.significant_motion(
        np.array([1 + 1j]), [4], 0.25
    ) == pytest.approx(2 * math.sqrt(2))
    with pytest.raises(ValueError):
        seakeeping.significant_motion([complex(1, math.nan)], [4], 0.25)


def test_msi_is_unqualified():
    with pytest.warns(UserWarning, match="frequency"):
        seakeeping.motion_sickness_incidence(0.111, 115 / 60)


@pytest.mark.parametrize("field", ["speeds", "rudder_angles_deg"])
def test_text_sweep(field):
    payload = stock.load_packaged_rudder_stock_torque_yaml().raw
    sweep = payload["sweep"]
    if field == "speeds":
        sweep[field]["values"] = "12"
    else:
        sweep[field] = "20"
    with pytest.raises(ValueError):
        stock.validate_rudder_stock_torque_input(payload)


@pytest.mark.parametrize(
    "bad", [{"behind_hull": "false"}, {"rho_kg_m3": True}, {"velocity_m_s": False}]
)
def test_stock_measurements(bad):
    args = dict(
        velocity_m_s=5,
        rho_kg_m3=1025,
        rudder_area_m2=20,
        rudder_span_m=5,
        rudder_angle_deg=20,
        stock_to_center_of_pressure_arm_m=0.75,
    )
    with pytest.raises(ValueError):
        stock.rudder_stock_torque(**(args | bad))


@pytest.mark.parametrize("bad", [False, np.bool_(True)])
def test_boolean_motion(bad):
    with pytest.raises(ValueError):
        seakeeping.simple_heave_rao(1, 1, bad)
    with pytest.raises(ValueError):
        seakeeping.significant_motion([bad], [4], 0.25)
    with pytest.raises(ValueError):
        seakeeping.natural_roll_period(True, 1)


def test_collision_preserves_table(tmp_path):
    result = stock.run_rudder_stock_torque_sweep(
        stock.load_packaged_rudder_stock_torque_yaml()
    )
    path = tmp_path / "rudder_stock_torque_sweep.json"
    path.write_text("previous")
    result["metadata"]["sidecars"]["artifact_manifest"] = path.name
    with pytest.raises(ValueError):
        stock.write_rudder_stock_torque_results(result, tmp_path, ("json",), ())
    assert path.read_text() == "previous"
    assert list(tmp_path.iterdir()) == [path]


@pytest.mark.parametrize("weight", [-100, 1001])
def test_moved_weight(weight):
    with pytest.raises(ValueError):
        submerged_bg_after_weight_shift(1000, 10, 9.5, weight, 2, 10)
    assert submerged_bg_after_weight_shift(1000, 10, 9.5, 100, 2, 10) == pytest.approx(
        -0.3
    )


def test_registry_solid_gm():
    entry = dict(
        hull_id="T-123",
        name="Test",
        loa_ft=180,
        beam_ft=36,
        draft_ft=10,
        kg_ft=12,
        km_ft=11,
        gm_ft=1,
    )
    assert validate_vessel_entry(entry)
    assert not validate_vessel_entry(entry | {"km_ft": 13})


def test_missing_bottom():
    tris = triangles((0, 2), (-1, 1), (0, 2))
    opened = [tri for tri in tris if any(p[2] for p in tri)]
    with pytest.raises(ValueError):
        symmetry_cut.check_symmetry_cut(
            [("box", opened)], location_in_mesh=(3, -0.5, 1)
        )


def test_duplicate_cut_names_cannot_hide_open_box():
    first = triangles((0, 2), (-0.5, 1.5), (0, 2))
    opened = [tri for tri in first if any(p[2] for p in tri)]
    second = triangles((4, 6), (-0.5, 1.5), (0, 2))
    args = dict(centreplane_y=0.5, location_in_mesh=(8, -0.25, 1))
    for body in (opened, first):
        with pytest.raises(ValueError, match="unique"):
            symmetry_cut.check_symmetry_cut([("box", body), ("box", second)], **args)
    with pytest.raises(ValueError, match="closed"):
        symmetry_cut.check_symmetry_cut([("a", opened), ("b", second)], **args)
    result = symmetry_cut.check_symmetry_cut([("a", first), ("b", second)], **args)
    assert result.ok
    assert set(result.sections) == {"a", "b"}


def test_symmetry_cut_rejects_invalid_measurements():
    faces = np.array(triangles(), dtype=np.int32)
    regions = [("box", faces)]
    args = dict(location_in_mesh=np.array([2, 0, 1], dtype=np.int32))
    assert symmetry_cut.check_symmetry_cut(regions, tolerance=np.int32(0), **args).ok
    for bad in (
        True, np.bool_(False), np.ma.masked, math.nan, math.inf, None, 1j, "0", "bad",
        np.timedelta64(1, "D"), np.datetime64("2025-01-01"), timedelta(1), datetime(2025, 1, 1),
    ):
        for field in ("tolerance", "centreplane_y", "location_in_mesh"):
            value = (2, bad, 1) if field == "location_in_mesh" else bad
            with pytest.raises((TypeError, ValueError)):
                symmetry_cut.check_symmetry_cut(regions, **(args | {field: value}))
        malformed = faces.tolist()
        malformed[0][0][0] = bad
        with pytest.raises((TypeError, ValueError)):
            symmetry_cut.check_symmetry_cut([("box", malformed)], **args)
    missing = np.ma.array(faces, mask=False)
    missing[:, :, 2] = np.ma.masked
    with pytest.raises(ValueError):
        symmetry_cut.check_symmetry_cut([("box", missing)], **args)
    with pytest.raises(ValueError):
        symmetry_cut.check_symmetry_cut(regions, tolerance=-1, **args)
    with pytest.raises(ValueError):
        symmetry_cut.check_symmetry_cut([(" ", faces)], **args)


def test_missing_location():
    with pytest.raises(ValueError):
        symmetry_cut.check_symmetry_cut(
            [("box", triangles())], location_in_mesh=(math.nan, -0.5, 1)
        )


def test_offset_cut():
    tris = triangles((0, 2), (-0.5, 1.5), (0, 2))
    cut = symmetry_cut.plane_section(tris, 0.5)
    assert cut.clean
    assert cut.kept.volume_m3 == pytest.approx(4)
    assert cut.discarded.volume_m3 == pytest.approx(4)


def test_diagonal_blade():
    blade = triangles((1.06, 1.15), (-2, 2), (-1, 2))
    solid = SolidIndex(
        [tuple(((s - d) / 2, (s + d) / 2, z) for s, d, z in tri) for tri in blade]
    )
    exact = 6 - (0.94**2 - 0.85**2) - 2 * 0.09
    coarse = classify_wetted_area(triangles(), 3, [solid])
    assert coarse.external_m2 == pytest.approx(exact, abs=0.01)
    split = classify_wetted_area(triangles(), 3, [solid], max_depth=6)
    assert split.undecided_m2 < coarse.undecided_m2
    assert split.external_m2 == pytest.approx(exact, abs=0.01)
    assert abs(split.external_m2 - exact) <= split.undecided_m2


def test_tank_density():
    row = capacity_table(box_body((0, 8), (-3, 3), (0, 4)), soundings_m=[2]).rows[0]
    with pytest.raises(ValueError):
        row.fsm_t_m(-1.025)
    assert row.fsm_t_m(1.025) == pytest.approx(147.6)


def test_full_sounding():
    table = capacity_table(box_body((0, 8), (-3, 3), (0, 3.5)))
    assert len(table.rows) == 51
    assert table.rows[-1].sounding_m == 3.5
    assert table.rows[-1].volume_m3 == pytest.approx(168)
