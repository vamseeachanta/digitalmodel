"""Synthetic analytic hull and RAO checks for the public pilot."""

import numpy as np
import pytest

from digitalmodel.hydrodynamics.hull_library import parametric_rao_pilot as pilot
from digitalmodel.hydrodynamics.hull_library.panel_inventory import _parse_gdf_to_entry
from digitalmodel.hydrodynamics.hull_library.parametric_form import form_report
from digitalmodel.hydrodynamics.hull_library.parametric_hull import _make_variation_id
from digitalmodel.hydrodynamics.hull_library.profile_schema import HullProfile


def profile(sections):
    return HullProfile.from_yaml_dict(dict(
        name="box", hull_type="barge", length_bp=100, beam=20, draft=5, depth=6,
        source="synthetic", stations=[
            dict(x_position=x, waterline_offsets=section)
            for x, section in zip(np.linspace(0, 100, len(sections)), sections)
        ],
    ))


def test_chine_volume():
    result = form_report(profile([[(0, 0), (1, 10), (5, 10)]] * 3))
    assert result.displaced_volume == pytest.approx(100 * (10 + 4 * 20))
    assert result.cb == pytest.approx(0.9)


def test_linear_area_moment():
    result = form_report(profile([[(0, b), (5, b)] for b in (10, 5)]))
    # Rectangle and triangle centroids at L/2 and L/3 respectively.
    assert (result.lcb_fraction + 0.5) * 100 == pytest.approx(400 / 9)


def keel_profile(second):
    return HullProfile.from_yaml_dict(dict(
        name="keel", hull_type="ship", length_bp=40, beam=14, draft=2, depth=3,
        source="synthetic", stations=[
            dict(x_position=0, waterline_offsets=[(0, 1), (2, 7)]),
            dict(x_position=40, waterline_offsets=second),
        ],
    ))


def test_rising_keel_starts_at_section():
    # Areas 2*(1+7)/2*2 = 16 and 2*(1+7)/2*1 = 8 m2; volume (16+8)/2*40 = 480 m3.
    result = form_report(keel_profile([(1, 1), (2, 7)]))
    assert result.displaced_volume == pytest.approx(480)
    assert result.cb == pytest.approx(480 / (40 * 14 * 2))


def test_dry_station_has_no_area():
    # Keel above the 2 m draft: areas 16 and 0 m2, waterline breadths 14 and 0 m.
    result = form_report(keel_profile([(2.5, 1), (3, 7)]))
    assert result.displaced_volume == pytest.approx(320)
    assert result.cwp == pytest.approx(0.5)


def test_gdf_reflected_extents(tmp_path):
    path = tmp_path / "box.gdf"
    path.write_text("box\n1 9.81\n1 1\n1\n0 0 -5\n0 10 -5\n50 10 -5\n50 0 -5\n")
    entry = _parse_gdf_to_entry(path, "synthetic")
    assert (entry.length_m, entry.beam_m) == (100, 20)


@pytest.mark.parametrize("defect", ["reversed", "duplicate"])
def test_wetted_box_edges(defect):
    vertices = np.array([[x, y, z] for z in (-5, 0) for x, y in
                         ((-50, -10), (50, -10), (50, 10), (-50, 10))])
    faces = [[3, 2, 1, 0], [0, 1, 5, 4], [1, 2, 6, 5],
             [2, 3, 7, 6], [3, 0, 4, 7]]
    mass, centre, _ = pilot.homogeneous_mass_properties(vertices, faces, 1025)
    assert mass == pytest.approx(10_250_000)
    assert centre == pytest.approx([0, 0, -2.5])
    if defect == "reversed":
        faces[1].reverse()
    else:
        faces.append(faces[1])
    with pytest.raises(ValueError, match="edge"):
        pilot.homogeneous_mass_properties(vertices, faces, 1025)


def test_convergence_reversed_grid():
    records = [dict(panel_count=n, heave_rao=[1, .7, .2],
                    omega_rad_s=[.5, .75, 1]) for n in (100, 200, 400)]
    records[-1]["omega_rad_s"].reverse()
    with pytest.raises(ValueError, match="frequenc"):
        pilot.convergence_record(records, {"convergence_absolute_tolerance_m_per_m": .05})


def test_no_heading_broadcast():
    with pytest.raises(ValueError, match="response"):
        pilot.database_entry(dict(geometry_sha256="0"*64, solver_version="test",
                                  case=dict(case_id="box", form="box", length_m=100, beam_m=20, draft_m=5),
                                  input_sha256="a"*64, panel_count=100,
                                  omega_rad_s=[.5, .75, 1], heading_deg=[0, 180],
                                  rao_real=np.zeros((3, 2, 6)), rao_imag=np.full((3, 1, 6), .4)))


@pytest.mark.parametrize("reference,absolute,relative", [
    (np.inf, .01, .05), (.4, np.inf, .05), (.4, .01, np.nan),
])
def test_finite_heave_bounds(reference, absolute, relative):
    with pytest.raises(ValueError):
        pilot.compare_heave([1, .8, .4], dict(omega_rad_s=[.5, .75, 1], heave_rao=[1, .8, reference]),
                            dict(heave_absolute_tolerance_m_per_m=absolute,
                                 heave_relative_tolerance=relative))


def test_length_ids_round_trip():
    for value in (1, 1.0004):
        name = _make_variation_id("box", 0, {"length_scale": value})
        assert float(name.split("=")[-1]) == value


@pytest.mark.parametrize("key", ["draft", "displacement"])
def test_boolean_dimension(key):
    data = profile([[(0, 10), (5, 10)]] * 2).to_yaml_dict()
    with pytest.raises(ValueError):
        HullProfile.from_yaml_dict(data | {key: True})
