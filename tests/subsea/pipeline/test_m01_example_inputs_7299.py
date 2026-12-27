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
    assert lb["sleepers"]["x_m"] == [250.0, 750.0]
    assert walk["sleepers"]["x_m"] == [250.0, 750.0, 1250.0, 1750.0, 2250.0, 2750.0]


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


# --- #7468 after-merge read: end restraint of the walking model -------------
# The walking line is 3000 m long, anchored at End A and free at End B. Its
# effective axial force builds up from the free end by axial friction, so it
# can never exceed mu_a * W * L (hand value below), whatever the temperature.

import numpy as np  # noqa: E402



def friction_limited_force(**kwargs):
    # Imported here so the behaviour tests above it still run on a tree
    # without the function (red proof on main).
    from digitalmodel.subsea.pipeline.global_buckling import buckling_cases

    return buckling_cases.friction_limited_force(**kwargs)

W_HAND = _hand_submerged_mass_kg_per_m() * G  # 296.757 N/m


def _walking(axial, temperatures=(40.0,)):
    return m01_cases(gravity_m_s2=G, temperature_rises_K=list(temperatures),
                     internal_pressures_pa=[0.0], axial_frictions=[axial],
                     lateral_frictions=[0.5], variants=("walking",))


def test_walking_case_records_its_end_conditions():
    (case,) = _walking(0.2)
    g = case["geometry"]
    assert (g["line_length_m"], g["end_a"], g["end_b"]) == (3000.0, "Anchored", "Free")


def test_walking_mu_0_2_is_not_susceptible():
    # 0.2 * 296.757 * 3000 = 178 054 N, below the 269 146 N critical force.
    result = evaluate_case(_walking(0.2)[0])
    assert result["driving_force_N"] == pytest.approx(0.2 * W_HAND * 3000.0, rel=1e-12)
    assert result["driving_force_N"] == pytest.approx(178_054, abs=1)
    assert result["critical_force_N"] == pytest.approx(269_146, abs=1)
    assert result["susceptible"] is False
    assert result["fully_restrained_force_N"] == pytest.approx(1_099_455, abs=1)


def test_walking_mu_0_5_force_is_capped_at_mu_w_l():
    # 0.5 * 296.757 * 3000 = 445 136 N; utilisation 445 136 / 312 734 = 1.42.
    results = [evaluate_case(c) for c in _walking(0.5, (40.0, 70.0, 100.0))]
    for r in results:
        assert r["driving_force_N"] == pytest.approx(445_136, abs=1)
        assert r["utilisation"] == pytest.approx(445_136 / 312_734, abs=1e-4)
        assert "friction-limited" in r["restraint"]


def test_walking_line_reaches_full_restraint_and_is_susceptible_below_the_cap():
    # 12 K, mu_a 0.5: fully restrained 329 836 N is below the cap
    # 0.5 * 296.757 * 3000 = 445 136 N, so full restraint is reached
    # 329 836 / (0.5 * 296.757) = 2 222.94 m from the free end, inside 3 000 m.
    # It still exceeds the 312 734 N critical force: utilisation 1.054686.
    (result,) = [evaluate_case(c) for c in _walking(0.5, (12.0,))]
    assert result["fully_restrained_force_N"] == pytest.approx(329_836, abs=1)
    assert result["driving_force_N"] == result["fully_restrained_force_N"]
    assert result["restraint"].startswith("fully restrained")
    assert result["driving_force_N"] / (0.5 * W_HAND) == pytest.approx(2_222.94, abs=0.01)
    assert result["critical_force_N"] == pytest.approx(312_734, abs=1)
    assert result["utilisation"] == pytest.approx(1.054686, abs=1e-6)
    assert result["susceptible"] is True


def test_lateral_buckling_model_stays_fully_restrained():
    (case,) = m01_cases(gravity_m_s2=G, temperature_rises_K=[40.0],
                        internal_pressures_pa=[0.0], axial_frictions=[0.2],
                        lateral_frictions=[0.5], variants=("lateral_buckling",))
    result = evaluate_case(case)
    # 212e9 * 0.0122313 m^2 * 1.06e-5 * 40 = 1 099 455 N, uncapped.
    assert result["driving_force_N"] == pytest.approx(1_099_455, abs=1)
    assert result["driving_force_N"] == result["fully_restrained_force_N"]
    assert result["restraint"].startswith("fully restrained")


def test_friction_limit_by_end_conditions():
    assert friction_limited_force(axial_friction=0.5, submerged_weight_N_m=300.0,
                                  line_length_m=1000.0, end_a="Anchored",
                                  end_b="Free") == pytest.approx(150_000.0)
    assert friction_limited_force(axial_friction=0.5, submerged_weight_N_m=300.0,
                                  line_length_m=1000.0, end_a="Free",
                                  end_b="Free") == pytest.approx(75_000.0)
    assert friction_limited_force(axial_friction=0.5, submerged_weight_N_m=300.0,
                                  line_length_m=1000.0, end_a="Anchored",
                                  end_b="Fixed") == math.inf


@pytest.mark.parametrize("end", ["Vessel1", "", "free", None, True])
def test_unknown_end_condition_is_refused(end):
    with pytest.raises((ValueError, TypeError)):
        friction_limited_force(axial_friction=0.5, submerged_weight_N_m=300.0,
                               line_length_m=1000.0, end_a="Anchored", end_b=end)


_BAD_SCALARS = [True, np.bool_(True), np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1 + 0j, "1.0", -1.0, 0.0, math.inf]


@pytest.mark.parametrize("bad", _BAD_SCALARS)
@pytest.mark.parametrize("field", ["axial_friction", "submerged_weight_N_m", "line_length_m"])
def test_friction_limit_refuses_bad_numbers(field, bad):
    kwargs = {"axial_friction": 0.5, "submerged_weight_N_m": 300.0, "line_length_m": 1000.0}
    kwargs[field] = bad
    with pytest.raises((ValueError, TypeError)):
        friction_limited_force(end_a="Anchored", end_b="Free", **kwargs)


def test_friction_limit_takes_numpy_integers():
    assert friction_limited_force(axial_friction=np.float64(0.5),
                                  submerged_weight_N_m=np.int64(300),
                                  line_length_m=np.int32(1000), end_a="Anchored",
                                  end_b="Free") == pytest.approx(150_000.0)


@pytest.mark.parametrize("key", ["line_length_m", "end_a", "end_b"])
def test_partial_end_conditions_are_refused(key):
    (case,) = _walking(0.2)
    del case["geometry"][key]
    with pytest.raises(ValueError, match="end conditions"):
        evaluate_case(case)


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.nan, None, np.timedelta64(1, "s"),
                                 1 + 0j, "0.5"])
def test_evaluate_case_refuses_bad_friction(bad):
    (case,) = _walking(0.2)
    case["soil"]["axial_friction"] = bad
    with pytest.raises((ValueError, TypeError)):
        evaluate_case(case)


def test_m01_cases_takes_numpy_integers_and_arrays():
    cases = m01_cases(gravity_m_s2=np.int64(10), temperature_rises_K=np.array([40, 70]),
                      internal_pressures_pa=[np.int64(0)], axial_frictions=np.array([0.5]),
                      lateral_frictions=[np.float32(0.5)], variants=("walking",))
    assert [c["load_case"]["temperature_rise_K"] for c in cases] == [40.0, 70.0]


@pytest.mark.parametrize("bad", [
    [np.timedelta64(40, "s")], [np.datetime64("2026-01-01")], [True], [np.bool_(True)],
    [np.nan], [None], [40 + 0j], ["40"], np.ma.masked_array([40.0, 70.0], mask=[0, 1]),
    40.0, [[40.0]],
])
def test_m01_cases_refuses_bad_temperatures(bad):
    with pytest.raises((ValueError, TypeError)):
        m01_cases(gravity_m_s2=G, temperature_rises_K=bad, internal_pressures_pa=[0.0],
                  axial_frictions=[0.5], lateral_frictions=[0.5], variants=("walking",))


@pytest.mark.parametrize("bad", ["walking", [True], [None], ["Walking"], None])
def test_m01_cases_refuses_bad_variants(bad):
    with pytest.raises((ValueError, TypeError, KeyError)):
        m01_cases(gravity_m_s2=G, temperature_rises_K=[40.0], internal_pressures_pa=[0.0],
                  axial_frictions=[0.5], lateral_frictions=[0.5], variants=bad)


@pytest.mark.parametrize("bad", _BAD_SCALARS)
def test_m01_pipe_refuses_bad_gravity(bad):
    with pytest.raises((ValueError, TypeError)):
        m01_pipe(read_m01_inputs("walking"), gravity_m_s2=bad)


@pytest.mark.parametrize("key", ["od_m", "id_m", "steel_density_kg_m3",
                                 "coating_density_kg_m3", "coating_thickness_m"])
@pytest.mark.parametrize("bad", [np.nan, None, True, "0.3", -1.0])
def test_m01_pipe_refuses_bad_row(key, bad):
    row = read_m01_inputs("walking")
    row["pipe"][key] = bad
    with pytest.raises((ValueError, TypeError)):
        m01_pipe(row, gravity_m_s2=G)


def test_m01_pipe_refuses_a_missing_pipe_block():
    with pytest.raises((ValueError, KeyError)):
        m01_pipe({}, gravity_m_s2=G)


def test_m01_pipe_refuses_bad_seawater_density():
    row = read_m01_inputs("walking")
    row["seawater_density_kg_m3"] = None
    with pytest.raises(TypeError, match="seawater_density_kg_m3"):
        m01_pipe(row, gravity_m_s2=G)


@pytest.mark.parametrize("rows", [
    [],                                             # empty table
    [[0, 0, 1], [0, 0, 1]],                         # repeated (0, 1) row
    [[0, 0, 1], [100, 0, float("nan")]],            # NaN factor
    [[0, 0, 1], [100, 0, "1.00106"]],               # text factor
    [[0, 0, 1], [True, 0, 1.00106]],                # boolean temperature
    [[0, 0, 1], [-100, 0, 0.99894]],                # negative temperature
])
def test_expansion_table_malformed_is_refused(rows):
    # Wrong values raise ValueError; wrong types (text, booleans) raise
    # TypeError, as digitalmodel.common.validate does everywhere.
    from digitalmodel.subsea.pipeline.global_buckling.m01_example_inputs import (
        _expansion_coefficient,
    )
    general = {"ExpansionTables": [{
        "Name": "Expansion table steel",
        "ExpansionTableTemperature, ExpansionTablePressure, ExpansionTableExpansionFactor": rows,
    }]}
    with pytest.raises((ValueError, TypeError)):
        _expansion_coefficient(general)
