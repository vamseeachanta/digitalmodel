"""Padeye design-space study: hand-worked sample table and refused inputs (#7174)."""

import datetime as dt
import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.lifting_lug.padeye_design_space import (
    MECHANISMS, SAMPLE_DESIGNS, PadeyeDesign, governing_table, mechanism_utilisations,
)

LOAD, FY, FEXX = 1000.0, 355.0, 482.0
D1, D2, D3, D4, D5 = SAMPLE_DESIGNS


def test_each_mechanism_governs_one_sample_design():
    rows = governing_table(SAMPLE_DESIGNS, LOAD, FY, FEXX)
    assert [row["governing"] for row in rows] == list(MECHANISMS)


def test_governing_values_by_hand():
    # Stresses in MPa for P = 1e6 N, over 0.90/0.40/0.45 Fy, 0.30 F_EXX and H2-1.
    weld_throat = 2.0 * math.pi * 90.0 * 4.0 / math.sqrt(2.0)
    expected = {
        D1: ("bearing", 1e6 / (50.0 * 50.0) / 319.5),
        D2: ("tear_out", 1e6 / (2.0 * 58.0 * 50.0) / 142.0),
        D3: ("net_tension", 1e6 / (96.0 * 50.0) / 159.75),
        D4: ("cheek_weld", 1e6 * 20.0 / 70.0 / weld_throat / 144.6),
        D5: ("out_of_plane", 1e6 / 7500.0 / 213.0 + 0.05e6 * 250.0 / 31250.0 / 266.25),
    }
    for design, (mechanism, value) in expected.items():
        got = mechanism_utilisations(design, LOAD, FY, FEXX)
        assert got[mechanism] == pytest.approx(value, rel=1e-12, abs=0)


def test_utilisation_is_linear_in_load_and_cheekless_weld_is_none():
    half = mechanism_utilisations(D4, LOAD / 2.0, FY, FEXX)
    full = mechanism_utilisations(D4, LOAD, FY, FEXX)
    for name in MECHANISMS:
        assert half[name] == pytest.approx(full[name] / 2.0, rel=1e-12, abs=0)
    plain = mechanism_utilisations(D1, LOAD, FY, FEXX)
    assert plain["cheek_weld"] is None and plain["governing"] == "bearing"


def test_numpy_numbers_are_accepted():
    design = replace(D5, plate_thickness_mm=np.int32(25), hole_height_mm=np.float32(250.0))
    got = mechanism_utilisations(design, np.int64(1000), np.int32(355), np.float64(482.0),
                                 side_fraction=np.float32(0.05))
    assert got["out_of_plane"] == pytest.approx(
        mechanism_utilisations(D5, LOAD, FY, FEXX)["out_of_plane"], rel=1e-6)


BAD = [True, np.bool_(False), None, "50", float("nan"), math.inf, 1 + 2j,
       dt.timedelta(1), dt.datetime(2026, 1, 1), np.ma.masked]
SCALARS = ["design_load_kn", "yield_mpa", "electrode_mpa", "side_fraction"]
GEOMETRY = ["pin_diameter_mm", "hole_diameter_mm", "plate_thickness_mm", "edge_distance_mm",
            "width_mm", "base_length_mm", "hole_height_mm", "cheek_thickness_mm",
            "cheek_radius_mm", "weld_leg_mm"]


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("name", SCALARS + GEOMETRY)
def test_malformed_inputs_are_refused(name, bad):
    args = {"design": D4, "design_load_kn": LOAD, "yield_mpa": FY, "electrode_mpa": FEXX,
            "side_fraction": 0.05}
    if name in SCALARS:
        args[name] = bad
    else:
        args["design"] = replace(D4, **{name: bad})
    with pytest.raises((TypeError, ValueError), match=rf"\b{name} must"):
        mechanism_utilisations(**args)


@pytest.mark.parametrize("change, match", [
    ({"pin_diameter_mm": 90.0}, "pin_diameter_mm must not exceed"),
    ({"edge_distance_mm": 42.0}, "edge_distance_mm and width_mm must"),
    ({"width_mm": 84.0}, "edge_distance_mm and width_mm must"),
    ({"cheek_radius_mm": 40.0}, "cheek_radius_mm must exceed"),
    ({"weld_leg_mm": 0.0}, "cheek_radius_mm must exceed"),
    ({"plate_thickness_mm": 0.0}, r"\bplate_thickness_mm must"),
])
def test_impossible_geometry_is_refused(change, match):
    with pytest.raises(ValueError, match=match):
        mechanism_utilisations(replace(D4, **change), LOAD, FY, FEXX)


@pytest.mark.parametrize("side", [-0.01, 1.5])
def test_side_fraction_outside_zero_to_one_is_refused(side):
    with pytest.raises(ValueError, match=r"\bside_fraction must"):
        mechanism_utilisations(D5, LOAD, FY, FEXX, side_fraction=side)


def test_design_must_be_a_padeye_design():
    with pytest.raises(TypeError, match="design must be a PadeyeDesign"):
        mechanism_utilisations({"name": "x"}, LOAD, FY, FEXX)
    assert isinstance(D1, PadeyeDesign)


@pytest.mark.parametrize("load", [0.0, -0.0, 5e-324, np.float32(0.0), np.int32(0)])
def test_governing_mechanism_does_not_depend_on_load(load):
    # Every utilisation is linear in the load, so a zero (or underflowing) load
    # keeps the governing mechanism of the geometry: D4 is still cheek_weld.
    rows = governing_table(SAMPLE_DESIGNS, load, FY, FEXX)
    assert [r["governing"] for r in rows] == list(MECHANISMS)
    if load == 0:
        assert all(r[k] == 0.0 for r in rows for k in MECHANISMS if r[k] is not None)
    assert mechanism_utilisations(D4, load, FY, FEXX)["governing"] == "cheek_weld"


def test_samples_vary_pin_clearance_and_fit_the_ring_weld():
    assert len({d.hole_diameter_mm - d.pin_diameter_mm for d in SAMPLE_DESIGNS}) > 1
    for d in (D4, D5):
        assert d.cheek_radius_mm + d.weld_leg_mm <= min(
            d.edge_distance_mm, d.width_mm / 2, d.hole_height_mm
        )


def test_revised_samples_by_hand():
    # D1 has two 134 mm shear paths and 248 mm net width. D5 has three
    # equally thick layers and a 10 mm leg on a 100 mm radius.
    first, last = governing_table([D1, D5], LOAD, FY, FEXX)
    assert first["tear_out"] == pytest.approx(1e6 / (13400 * 142))
    assert first["net_tension"] == pytest.approx(1e6 / (12400 * 159.75))
    assert last["cheek_weld"] == pytest.approx(1e6 / (3 * math.sqrt(2) * math.pi * 1000 * 144.6))


@pytest.mark.parametrize("design, field", [
    (replace(D1, hole_height_mm=D1.hole_diameter_mm / 2), "hole_height_mm"),
    (replace(D4, edge_distance_mm=93), "edge_distance_mm"),
    (replace(D4, width_mm=187), "width_mm"),
    (replace(D4, hole_height_mm=93), "hole_height_mm"),
    (replace(D4, weld_leg_mm=21, edge_distance_mm=120, width_mm=240), "cheek_thickness_mm"),
    (replace(D5, weld_leg_mm=12), "weld_leg_mm"),
])
def test_hole_and_full_ring_weld_must_fit(design, field):
    with pytest.raises(ValueError, match=field):
        mechanism_utilisations(design, LOAD, FY, FEXX)


@pytest.mark.parametrize("designs", [[], "", [None], [replace(D1, name=None)], [replace(D1, name=" ")]])
def test_table_requires_named_designs(designs):
    with pytest.raises((TypeError, ValueError), match="design|name"):
        governing_table(designs, LOAD, FY, FEXX)


@pytest.mark.parametrize("design, load, fy, electrode", [
    (D1, 1e308, FY, FEXX),
    (D1, LOAD, 5e-324, FEXX),
    (D4, LOAD, FY, 5e-324),
    (replace(D1, pin_diameter_mm=5e-324), 0, FY, FEXX),
    (replace(D1, plate_thickness_mm=5e-324), LOAD, FY, FEXX),
    (replace(D1, plate_thickness_mm=1e200), LOAD, FY, FEXX),
    (replace(D1, width_mm=1e308), LOAD, FY, FEXX),
    (replace(D1, pin_diameter_mm=1e-300), 1e20, FY, FEXX),
])
def test_unrepresentable_stresses_are_refused(design, load, fy, electrode):
    with pytest.raises(ValueError):
        mechanism_utilisations(design, load, fy, electrode)
