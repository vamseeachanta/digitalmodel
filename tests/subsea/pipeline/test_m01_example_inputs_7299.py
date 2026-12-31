"""M01 lateral buckling and walking example inputs (#7299, model-library link).

Comparator: every spot value below was read by hand from the public Orcina M01
example models held in docs/domains/orcaflex/examples/modular/M01/ (OrcaFlex SI
units: te/m^3, kPa, kN). The submerged mass is a hand calculation from those
inputs, written out here independently of the reader.
"""

import math

import pytest

from digitalmodel.subsea.pipeline.global_buckling.buckling_cases import evaluate_case
from digitalmodel.subsea.pipeline.global_buckling.m01_example_inputs import (
    VARIANTS,
    m01_cases,
    m01_pipe,
    read_m01_inputs,
)

# Standard acceleration of gravity, 9.80665 m/s^2 (3rd CGPM, 1901). The M01
# files state no gravity, so the tests pass it in.
G = 9.80665


def _hand_submerged_mass_kg_per_m():
    od, id_, coat = 0.2731, 0.24292, 0.03
    steel = math.pi / 4 * (od**2 - id_**2) * 7850.0
    coating = math.pi / 4 * ((od + 2 * coat) ** 2 - od**2) * 825.0
    displaced = math.pi / 4 * (od + 2 * coat) ** 2 * 1025.0
    return steel + coating - displaced


def test_variants_are_the_two_held_models():
    assert set(VARIANTS) == {"lateral_buckling", "walking"}


@pytest.mark.parametrize("variant", ["lateral_buckling", "walking"])
def test_pipe_and_seabed_spot_values(variant):
    row = read_m01_inputs(variant)
    pipe = row["pipe"]
    assert pipe["od_m"] == 0.2731
    assert pipe["id_m"] == 0.24292
    assert pipe["wt_m"] == pytest.approx(0.01509, rel=1e-12)
    assert pipe["steel_density_kg_m3"] == 7850.0
    assert pipe["coating_thickness_m"] == 0.03
    assert pipe["coating_density_kg_m3"] == 825.0
    assert row["material"]["e_modulus_pa"] == pytest.approx(212e9)
    assert row["material"]["poisson_ratio"] == 0.293
    # Expansion table steel: factor 1.00106 at 100 degC and 1.00212 at 200 degC.
    assert row["material"]["thermal_expansion_per_K"] == pytest.approx(1.06e-5, rel=1e-9)
    assert row["seawater_density_kg_m3"] == 1025.0
    assert row["soil"]["line_type_axial_friction"] == 0.5
    assert row["soil"]["line_type_lateral_friction"] == 0.5
    assert row["soil"]["profile_section_to_arclength_m"] == 1500.0
    assert row["soil"]["lateral_resistance_profile"] == [
        [0.0, 0.0], [0.011075575, 4.418445871], [0.49965, 0.396297566], [1.0, 0.396297566]]
    assert row["as_laid_tension_n"] == 0.0
    assert row["sleepers"]["support_lateral_friction"] == 0.1
    assert row["contents"] == "not established"


def test_variant_geometry_spot_values():
    lb, walk = read_m01_inputs("lateral_buckling"), read_m01_inputs("walking")
    assert lb["line_length_m"] == 1000.0
    assert walk["line_length_m"] == 3000.0
    assert (lb["end_a"], lb["end_b"]) == ("Anchored", "Anchored")
    assert (walk["end_a"], walk["end_b"]) == ("Anchored", "Free")
    assert lb["sleepers"]["buoy_origin_x_m"] == [250.0, 750.0]
    assert walk["sleepers"]["buoy_origin_x_m"] == [250.0, 750.0, 1250.0, 1750.0, 2250.0, 2750.0]


def test_submerged_weight_is_the_hand_value():
    mass = _hand_submerged_mass_kg_per_m()
    assert mass == pytest.approx(30.26, abs=0.01)  # 96.02 + 23.57 - 89.32 kg/m
    pipe = m01_pipe(read_m01_inputs("lateral_buckling"), gravity_m_s2=G)
    assert pipe["submerged_weight_n_per_m"] == pytest.approx(mass * G, rel=1e-12)
    assert pipe["od_m"] == 0.2731 and pipe["wt_m"] == pytest.approx(0.01509)


def test_gravity_is_required_and_checked():
    row = read_m01_inputs("walking")
    with pytest.raises(ValueError, match="gravity"):
        m01_pipe(row, gravity_m_s2=0.0)


def test_unknown_variant_is_refused():
    with pytest.raises(KeyError):
        read_m01_inputs("upheaval")


def test_worked_matrix_two_models_three_temperatures_two_pressures():
    # Friction is the caller's: the models replace the line-type lateral
    # coefficient with a resistance profile over the first 1500 m of arclength.
    cases = m01_cases(gravity_m_s2=G, temperature_rises_K=[40.0, 70.0, 100.0],
                      internal_pressures_pa=[0.0, 10e6], axial_frictions=[0.5],
                      lateral_frictions=[0.5])
    assert len(cases) == 2 * 3 * 2
    first = cases[0]
    assert first["geometry"]["pipe"] == "m01-lateral_buckling"
    assert first["soil"]["axial_friction"] == 0.5
    assert first["material"]["thermal_expansion_per_K"] == pytest.approx(1.06e-5)
    assert first["load_case"]["residual_lay_tension_N"] == 0.0
    results = [evaluate_case(case) for case in cases]
    assert all(r["status"] == "incomplete" for r in results)
    # Driving force rises with temperature for a fixed pressure.
    lb_p0 = [r["driving_force_N"] for r, c in zip(results, cases)
             if c["geometry"]["pipe"] == "m01-lateral_buckling"
             and c["load_case"]["internal_pressure_pa"] == 0.0]
    assert lb_p0 == sorted(lb_p0) and len(lb_p0) == 3


def test_one_pass_ranges_apply_to_both_models():
    cases = m01_cases(gravity_m_s2=G, temperature_rises_K=iter([40, 70, 100]),
                      internal_pressures_pa=iter([0, 1e7]), axial_frictions=iter([0.5]),
                      lateral_frictions=iter([0.5]))
    assert len(cases) == 12
    assert [c["load_case"] for c in cases[:6]] == [c["load_case"] for c in cases[6:]]
