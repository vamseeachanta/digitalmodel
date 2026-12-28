"""M01 lateral buckling and walking example inputs (#7299, model-library link).

Comparator: every spot value below was read by hand from the public Orcina M01
example models held in docs/domains/orcaflex/examples/modular/M01/ (OrcaFlex SI
units: te/m^3, kPa, kN). The submerged mass is a hand calculation from those
inputs, written out here independently of the reader.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.global_buckling.buckling_cases import (
    evaluate_case,
    friction_limited_force,
)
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


# --- #7468 after-merge read: end restraint of the walking model -------------
W_HAND = _hand_submerged_mass_kg_per_m() * G  # 296.757 N/m
RISE_M = 100.0  # -900 - (-1000), 03_environment.yml profile at x = 0 and 3000 m


def _walking(axial, temperatures=(40.0,)):
    return m01_cases(gravity_m_s2=G, temperature_rises_K=list(temperatures),
                     internal_pressures_pa=[0.0], axial_frictions=[axial],
                     lateral_frictions=[0.5], variants=("walking",))


def test_walking_case_records_its_end_conditions():
    (case,) = _walking(0.2)
    g = case["geometry"]
    assert (g["line_length_m"], g["end_a"], g["end_b"]) == (3000.0, "Anchored", "Free")
    assert g["seabed_elevation_range_m"] == pytest.approx(RISE_M, abs=1e-9)


def test_lateral_buckling_seabed_range_reaches_its_end_b():
    # The 950 to 1000 m profile interval rises 2.431 m (-973.272 to -970.841).
    # End B is 0.457323 m short of 1000 m, giving 29.136765 m above End A.
    assert read_m01_inputs("lateral_buckling")["seabed_elevation_range_m"] == pytest.approx(
        1000 - 970.841 - 0.457323 / 50 * 2.431, abs=1e-6)


@pytest.mark.parametrize("density, critical, utilisation", [
    (0, 269_145.56, 4.084982),
    (800, 415_210.07, 2.647948),
])
def test_walking_empty_pipe_estimate_never_limits_heated_line(density, critical, utilisation):
    # Synthetic liquid density in kg/m³. Orcina's contents.txt is unavailable.
    # At 40 K and zero pressure, EA alpha dT uses the steel annulus alone.
    (case,) = _walking(0.2)
    case["geometry"]["submerged_weight_n_per_m"] += density * math.pi / 4 * 0.24292**2 * G
    result = evaluate_case(case)
    assert result["driving_force_N"] == pytest.approx(1_099_454.77, abs=0.01)
    assert result["driving_force_N"] == result["fully_restrained_force_N"]
    assert result["critical_force_N"] == pytest.approx(critical, abs=0.01)
    assert result["utilisation"] == pytest.approx(utilisation, abs=1e-6)
    assert result["susceptible"] is True
    assert result["friction_estimate_N"] == pytest.approx(W_HAND * (0.2 * 3000 + RISE_M))
    assert "empty pipe" in result["restraint"]
    assert "for information only" in result["restraint"]


@pytest.mark.parametrize("axial, lateral", [
    (0.02, 0.02), (0.3, 0.5), (0.25, 0.3), (0.35, 0.6), (0.4, 0.8), (0.5, 0.5),
])
def test_walking_slope_and_sleeper_cases_are_susceptible(axial, lateral):
    (case,) = m01_cases(gravity_m_s2=G, temperature_rises_K=[40.0],
                        internal_pressures_pa=[0.0], axial_frictions=[axial],
                        lateral_frictions=[lateral], variants=("walking",))
    result = evaluate_case(case)
    assert result["driving_force_N"] == pytest.approx(1_099_454.77, abs=0.01)
    assert result["friction_estimate_N"] == pytest.approx(W_HAND * (axial * 3000 + RISE_M))
    assert "sleepers" in result["restraint"]
    assert result["susceptible"] is True


def test_walking_line_is_susceptible_below_the_empty_pipe_estimate():
    result = evaluate_case(_walking(0.5, (12.0,))[0])
    assert result["friction_estimate_N"] == pytest.approx(474_811.30, abs=0.01)
    assert result["driving_force_N"] == pytest.approx(329_836.43, abs=0.01)
    assert result["restraint"].startswith("fully restrained assumed for screening")
    assert result["critical_force_N"] == pytest.approx(312_734, abs=1)
    assert result["utilisation"] == pytest.approx(1.054686, abs=1e-6)
    assert result["susceptible"] is True


def test_reversed_walking_ends_are_only_assumed_fully_restrained():
    # Expansion downhill means the unsigned elevation range overstates resistance.
    (case,) = _walking(0.5, (16.0,))
    case["geometry"].update(end_a="Free", end_b="Anchored")
    result = evaluate_case(case)
    assert result["driving_force_N"] == pytest.approx(439_781.91, abs=0.01)
    assert result["restraint"].startswith(
        "fully restrained assumed for screening (End A Free, End B Anchored)")
    assert "for information only" in result["restraint"]
    assert "not established" in result["restraint"]


def test_lateral_buckling_model_stays_fully_restrained():
    (case,) = m01_cases(gravity_m_s2=G, temperature_rises_K=[40.0],
                        internal_pressures_pa=[0.0], axial_frictions=[0.2],
                        lateral_frictions=[0.5], variants=("lateral_buckling",))
    result = evaluate_case(case)
    assert result["friction_estimate_N"] is None
    assert result["driving_force_N"] == pytest.approx(1_099_455, abs=1)
    assert result["driving_force_N"] == result["fully_restrained_force_N"]
    assert result["restraint"] == "fully restrained (End A Anchored, End B Anchored)"


def test_friction_limit_by_end_conditions():
    assert friction_limited_force(axial_friction=0.5, submerged_weight_N_m=300.0,
                                  line_length_m=1000.0, end_a="Anchored",
                                  end_b="Free", seabed_elevation_range_m=0.0) == pytest.approx(150_000.0)
    # 300 * (0.5 * 1000 + 20) = 156 000 N; both free: 300 * (250 + 20) = 81 000 N.
    assert friction_limited_force(axial_friction=0.5, submerged_weight_N_m=300.0,
                                  line_length_m=1000.0, end_a="Anchored", end_b="Free",
                                  seabed_elevation_range_m=20.0) == pytest.approx(156_000.0)
    assert friction_limited_force(axial_friction=0.5, submerged_weight_N_m=300.0,
                                  line_length_m=1000.0, end_a="Free", end_b="Free",
                                  seabed_elevation_range_m=20.0) == pytest.approx(81_000.0)
    assert friction_limited_force(axial_friction=0.5, submerged_weight_N_m=300.0,
                                  line_length_m=1000.0, end_a="Free",
                                  end_b="Free", seabed_elevation_range_m=0) == pytest.approx(75_000.0)
    assert friction_limited_force(axial_friction=0.5, submerged_weight_N_m=300.0,
                                  line_length_m=1000.0, end_a="Anchored",
                                  end_b="Fixed", seabed_elevation_range_m=20.0) == math.inf


@pytest.mark.parametrize("end", ["Vessel1", "", "free", None, True])
def test_unknown_end_condition_is_refused(end):
    with pytest.raises((ValueError, TypeError)):
        friction_limited_force(axial_friction=0.5, submerged_weight_N_m=300.0,
                               line_length_m=1000.0, end_a="Anchored", end_b=end,
                               seabed_elevation_range_m=0.0)


_BAD_SCALARS = [True, np.bool_(True), np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), 1 + 0j, "1.0", -1.0, 0.0, math.inf]


@pytest.mark.parametrize("bad", _BAD_SCALARS)
@pytest.mark.parametrize("field", ["axial_friction", "submerged_weight_N_m", "line_length_m",
                                   "seabed_elevation_range_m"])
def test_friction_limit_refuses_bad_numbers(field, bad):
    if field == "seabed_elevation_range_m" and bad == 0.0:
        pytest.skip("a flat seabed (zero range) is in the domain")
    kwargs = {"axial_friction": 0.5, "submerged_weight_N_m": 300.0, "line_length_m": 1000.0,
              "seabed_elevation_range_m": 0.0}
    kwargs[field] = bad
    with pytest.raises((ValueError, TypeError)):
        friction_limited_force(end_a="Anchored", end_b="Free", **kwargs)


def test_friction_limit_takes_numpy_integers():
    assert friction_limited_force(axial_friction=np.float64(0.5),
                                  submerged_weight_N_m=np.int64(300),
                                  line_length_m=np.int32(1000), end_a="Anchored",
                                  end_b="Free",
                                  seabed_elevation_range_m=np.int32(20)) == pytest.approx(156_000.0)


@pytest.mark.parametrize("key", ["line_length_m", "end_a", "end_b",
                                 "seabed_elevation_range_m"])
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


@pytest.mark.parametrize("bad", [*_BAD_SCALARS, np.ma.masked, "broken"])
def test_evaluate_case_checks_empty_pipe_weight(bad):
    (case,) = _walking(0.2)
    case["geometry"]["empty_pipe_weight_n_per_m"] = bad
    with pytest.raises((ValueError, TypeError), match="weight"):
        evaluate_case(case)


def test_evaluate_case_integer_weight_and_missing_reference():
    (case,) = _walking(0.2)
    case["geometry"]["empty_pipe_weight_n_per_m"] = np.int32(300)
    assert evaluate_case(case)["friction_estimate_N"] == 210_000
    del case["geometry"]["empty_pipe_weight_n_per_m"]
    result = evaluate_case(case)
    assert "supplied weight" in result["restraint"]
    assert result["friction_estimate_N"] == pytest.approx(W_HAND * 700)


@pytest.mark.parametrize("block, field", [
    ("geometry", "pipe"), ("material", "type"), ("load_case", "type"),
    ("soil", "friction_basis"), ("criteria", "acceptance"),
])
def test_evaluate_case_refuses_invalid_labels(block, field):
    (case,) = _walking(0.2)
    for bad in (None, np.nan, True, np.bool_(True), np.ma.masked, np.timedelta64(1, "s"),
                np.datetime64("NaT"), 1j, "   "):
        case[block][field] = bad
        with pytest.raises((TypeError, ValueError), match=field):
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


def _seabed_env(rows, **extra):
    env = {"SeabedType": "Profile", "SeabedOrigin": [0, 0], "SeabedSlopeDirection": 0,
           "SeabedProfileDistanceFromSeabedOrigin, SeabedProfileZ": rows}
    env.update(extra)
    return env


_ENDS = [["Anchored", 0, 0, 0.1], ["Free", 300, 0, -90]]


def test_seabed_range_takes_numpy_integers_and_holds_beyond_the_profile():
    from digitalmodel.subsea.pipeline.global_buckling.m01_example_inputs import (
        _seabed_elevation_range,
    )
    rows = [[np.int32(0), np.int32(-100)], [100, -95], [200, -90.0]]
    # End B at x = 300 is past the last point: held at -90, range 10 m.
    assert _seabed_elevation_range(_seabed_env(rows), _ENDS) == pytest.approx(10.0)
    # End B at x = 50: z = -97.5 (linear), range 2.5 m.
    ends = [["Anchored", 0, 0, 0], ["Free", np.int64(50), 0, 0]]
    assert _seabed_elevation_range(_seabed_env(rows), ends) == pytest.approx(2.5)


@pytest.mark.parametrize("env", [
    _seabed_env([[0, -100], [100, float("nan")]]),          # NaN z
    _seabed_env([[0, -100], [100, None]]),                  # missing value
    _seabed_env([[0, -100], [0, -90]]),                     # repeated distance
    _seabed_env([[0, -100]]),                               # one point
    _seabed_env([[0, -100], [100, True]]),                  # boolean z
    _seabed_env([[0, -100], [100, "-90"]]),                 # text z
    _seabed_env([[0, -100], [100, -90]], SeabedType="Flat"),
    _seabed_env([[0, -100], [100, -90]], SeabedSlopeDirection=float("nan")),
    {"SeabedType": "Profile", "SeabedOrigin": [0, 0], "SeabedSlopeDirection": 0},
])
def test_seabed_range_refuses_malformed_profiles(env):
    from digitalmodel.subsea.pipeline.global_buckling.m01_example_inputs import (
        _seabed_elevation_range,
    )
    with pytest.raises((ValueError, TypeError, KeyError)):
        _seabed_elevation_range(env, _ENDS)


@pytest.mark.parametrize("bad", [True, np.bool_(True), np.nan, None, np.timedelta64(1, "s"),
                                 1 + 0j, "100", -1.0, math.inf])
def test_evaluate_case_refuses_bad_seabed_range(bad):
    (case,) = _walking(0.2)
    case["geometry"]["seabed_elevation_range_m"] = bad
    with pytest.raises((ValueError, TypeError)):
        evaluate_case(case)


def test_one_pass_ranges_apply_to_both_models():
    cases = m01_cases(gravity_m_s2=G, temperature_rises_K=iter([40, 70, 100]),
                      internal_pressures_pa=iter([0, 1e7]), axial_frictions=iter([0.5]),
                      lateral_frictions=iter([0.5]))
    assert len(cases) == 12
    assert [c["load_case"] for c in cases[:6]] == [c["load_case"] for c in cases[6:]]


@pytest.mark.parametrize("make", [iter, lambda v: (x for x in v), tuple, np.array])
def test_m01_cases_accepts_one_pass_and_sequence_ranges(make):
    # Main #9205 reads each range once into a tuple; the PR's validation
    # then runs on that tuple, so iterators and generators pass it.
    cases = m01_cases(gravity_m_s2=G, temperature_rises_K=make([40.0, 70.0]),
                      internal_pressures_pa=make([0.0]), axial_frictions=make([0.5]),
                      lateral_frictions=make([0.5]), variants=("walking",))
    assert [c["load_case"]["temperature_rise_K"] for c in cases] == [40.0, 70.0]


@pytest.mark.parametrize("bad", [
    iter([40.0, np.nan]), iter([True]), iter([None]), iter(["40"]), iter([]),
    (x for x in [40.0, -1.0]), iter([[40.0]]), iter([np.timedelta64(40, "s")]),
    np.ma.masked_array([40.0, 70.0], mask=[0, 1]), [], "40", None, np.int32(40),
])
def test_m01_cases_refuses_bad_one_pass_ranges(bad):
    with pytest.raises((ValueError, TypeError)):
        m01_cases(gravity_m_s2=G, temperature_rises_K=bad, internal_pressures_pa=[0.0],
                  axial_frictions=[0.5], lateral_frictions=[0.5], variants=("walking",))


@pytest.mark.parametrize("field", [
    "temperature_rises_K", "internal_pressures_pa", "axial_frictions", "lateral_frictions",
])
@pytest.mark.parametrize("values", [[], b"40", bytearray(b"40")])
def test_m01_cases_refuses_missing_or_encoded_ranges_even_without_variants(field, values):
    ranges = dict(temperature_rises_K=[40], internal_pressures_pa=[0],
                  axial_frictions=[0.2], lateral_frictions=[0.5])
    ranges[field] = values
    with pytest.raises((ValueError, TypeError), match=field):
        m01_cases(gravity_m_s2=G, variants=(), **ranges)


@pytest.mark.parametrize("field", ["temperature_rises_K", "axial_frictions", "lateral_frictions"])
def test_m01_cases_checks_positive_ranges_even_without_variants(field):
    ranges = dict(temperature_rises_K=[40], internal_pressures_pa=[0],
                  axial_frictions=[0.2], lateral_frictions=[0.5])
    ranges[field] = [np.int32(0)]
    with pytest.raises(ValueError, match=field):
        m01_cases(gravity_m_s2=G, variants=(), **ranges)


@pytest.mark.parametrize("examples", [None, np.bool_(True), np.ma.masked, "  "])
def test_m01_cases_checks_examples_path_even_without_variants(examples):
    with pytest.raises((TypeError, ValueError), match="examples"):
        m01_cases(gravity_m_s2=G, temperature_rises_K=[40], internal_pressures_pa=[0],
                  axial_frictions=[0.2], lateral_frictions=[0.5], variants=(), examples=examples)
