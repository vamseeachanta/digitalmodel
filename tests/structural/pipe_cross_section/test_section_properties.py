# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Steel section properties and input validation (#3310).

Comparators: closed forms written out with numbers, and an independent
midpoint integration over the annulus that does not call the formulas.
"""

import math

import pytest

from digitalmodel.structural.pipe_cross_section import PipeCrossSection


def annulus_integrals(d_o, d_i, n_r=400, n_t=720):
    """Midpoint quadrature of A, I about a diameter and Zp over an annulus [m]."""
    r_in, r_out = d_i / 2, d_o / 2
    dr, dt = (r_out - r_in) / n_r, 2 * math.pi / n_t
    area = inertia = first_upper = 0.0
    for a in range(n_r):
        s = r_in + (a + 0.5) * dr
        for b in range(n_t):
            y = s * math.sin((b + 0.5) * dt)
            da = s * dr * dt
            area += da
            inertia += y * y * da
            if y > 0:
                first_upper += y * da
    return area, inertia, 2 * first_upper


def test_worked_example_closed_forms():
    pipe = PipeCrossSection(steel_od_mm=200.0, steel_wt_mm=10.0)
    assert pipe.inner_diameter_mm == pytest.approx(180.0, rel=1e-15)
    area = math.pi * (0.2**2 - 0.18**2) / 4
    inertia = math.pi * (0.2**4 - 0.18**4) / 64
    assert pipe.steel_area_m2 == pytest.approx(area, rel=1e-12)
    assert pipe.steel_area_m2 == pytest.approx(5.96903e-3, rel=1e-5)
    assert pipe.steel_second_moment_m4 == pytest.approx(inertia, rel=1e-12)
    assert pipe.steel_second_moment_m4 == pytest.approx(2.70098e-5, rel=1e-5)
    assert pipe.steel_polar_moment_m4 == pytest.approx(2 * inertia, rel=1e-12)
    assert pipe.steel_elastic_section_modulus_m3 == pytest.approx(inertia / 0.1, rel=1e-12)
    assert pipe.steel_plastic_section_modulus_m3 == pytest.approx(0.002168 / 6, rel=1e-12)
    assert pipe.steel_radius_of_gyration_m == pytest.approx(0.067268, rel=1e-5)
    assert pipe.get_section_properties()["steel_second_moment_m4"] == pipe.steel_second_moment_m4


@pytest.mark.parametrize("wall_mm", [5.0, 10.0, 50.0, 100.0])
def test_section_properties_match_independent_quadrature(wall_mm):
    pipe = PipeCrossSection(steel_od_mm=200.0, steel_wt_mm=wall_mm)
    area, inertia, plastic = annulus_integrals(0.2, 0.2 - 2 * wall_mm / 1000)
    # Midpoint error is O(h^2); 1e-4 is fixed here before comparison.
    assert pipe.steel_area_m2 == pytest.approx(area, rel=1e-4)
    assert pipe.steel_second_moment_m4 == pytest.approx(inertia, rel=1e-4)
    assert pipe.steel_plastic_section_modulus_m3 == pytest.approx(plastic, rel=1e-4)


def test_shape_factor_limits():
    solid = PipeCrossSection(steel_od_mm=200.0, steel_wt_mm=100.0)
    assert solid.inner_diameter_mm == 0
    assert (solid.steel_plastic_section_modulus_m3 / solid.steel_elastic_section_modulus_m3
            == pytest.approx(16 / (3 * math.pi), rel=1e-12))
    thin = PipeCrossSection(steel_od_mm=1000.0, steel_wt_mm=0.01)
    assert (thin.steel_plastic_section_modulus_m3 / thin.steel_elastic_section_modulus_m3
            == pytest.approx(4 / math.pi, rel=1e-4))


def test_coatings_do_not_change_steel_properties():
    bare = PipeCrossSection(steel_od_mm=200.0, steel_wt_mm=10.0)
    coated = PipeCrossSection(steel_od_mm=200.0, steel_wt_mm=10.0,
                              lpp_thickness_mm=3.0, concrete_thickness_mm=40.0)
    assert coated.get_section_properties() == bare.get_section_properties()


@pytest.mark.parametrize("kwargs", [
    {"steel_od_mm": 100.0, "steel_wt_mm": 60.0},   # bore would be -20 mm
    {"steel_od_mm": 100.0, "steel_wt_mm": 0.0},
    {"steel_od_mm": 0.0, "steel_wt_mm": 0.0},
    {"steel_od_mm": -100.0, "steel_wt_mm": 5.0},
    {"steel_od_mm": math.nan, "steel_wt_mm": 5.0},
    {"steel_od_mm": 100.0, "steel_wt_mm": 5.0, "lpp_thickness_mm": -1.0},
    {"steel_od_mm": 100.0, "steel_wt_mm": 5.0, "concrete_thickness_mm": -1.0},
    {"steel_od_mm": 100.0, "steel_wt_mm": 5.0, "steel_density": 0.0},
    {"steel_od_mm": 100.0, "steel_wt_mm": 5.0, "concrete_thickness_mm": 40.0,
     "concrete_density": 0.0},
    {"steel_od_mm": 100.0, "steel_wt_mm": 5.0, "seawater_density": -1.0},
    {"steel_od_mm": 100.0, "steel_wt_mm": 5.0, "internal_fluid_density": math.inf},
])
def test_impossible_inputs_raise(kwargs):
    with pytest.raises(ValueError):
        PipeCrossSection(**kwargs)


def test_from_dict_without_geometry_raises():
    with pytest.raises(ValueError):
        PipeCrossSection.from_dict({"pipe_cross_section": {}})


def test_unused_layer_density_is_not_checked():
    pipe = PipeCrossSection(steel_od_mm=100.0, steel_wt_mm=5.0, concrete_density=0.0)
    assert len(pipe.layers) == 1


def test_geometry_is_immutable():
    from dataclasses import FrozenInstanceError, replace

    pipe = PipeCrossSection(200, 10, steel_density=7800)
    with pytest.raises(FrozenInstanceError):
        pipe.steel_wt_mm = 5
    thinner = replace(pipe, steel_wt_mm=5)
    assert thinner.inner_diameter_mm == 190
    assert thinner.total_weight_in_air_kg_m == pytest.approx(7800 * math.pi * (0.2**2 - 0.19**2) / 4)


def test_solid_bar_figure():
    from digitalmodel.structural.pipe_cross_section.visualization import PipeCrossSectionVisualizer

    bar = PipeCrossSection(200, 100)
    fig = PipeCrossSectionVisualizer(bar).create_cross_section_figure()
    assert [trace.name for trace in fig.data] == ["Steel Pipe"]
    assert max(fig.data[0].x) == pytest.approx(100)
