# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Follow-up to #7330 (after-merge read): end moments, case ids and input domain.

Comparator for the end moment: Hetenyi (1946), semi-infinite beam on a linear
Winkler foundation under an end couple M0 alone,
M(z) = M0 exp(-beta z) (cos(beta z) + sin(beta z)), beta = (k / 4 EI)**0.25.
dM/dz = -2 beta M0 exp(-beta z) sin(beta z) <= 0 on 0 <= beta z <= pi, so
Mmax = M0 at z = 0. All pile, soil and load values are assumed examples.
"""

from __future__ import annotations

import copy
import datetime
import math

import numpy as np
import pytest
import yaml

from digitalmodel.geotechnical.lateral_pile_cases import (
    expand_case_matrix,
    run_lateral_pile_case,
    write_case_specs,
)

K, EI = 40000.0, 10000.0
BETA = (K / (4 * EI)) ** 0.25  # (40000 / 40000)**0.25 = 1 1/m


def winkler(shear: float, moment: float, nodes: int = 481) -> dict:
    return {
        "geometry": {"diameter_m": 1.0, "embedded_length_m": 12.0, "ei_kn_m2": EI},
        "soil": {"method": "linear_winkler", "modulus_kn_m2": K},
        "load_case": {"head_shear_kn": shear, "head_moment_kn_m": moment, "cyclic": False},
        "numerics": {"nodes": nodes},
    }


def clay(shear: float = 100.0, moment: float = 0.0, nodes: int = 121) -> dict:
    """The soft-clay base case of test_lateral_pile_cases_7317.py."""
    return {
        "geometry": {"diameter_m": 1.0, "embedded_length_m": 30.0, "ei_kn_m2": 2.0e6},
        "soil": {"method": "matlock_1970_soft_clay", "layers": [
            {"top_m": 0.0, "bottom_m": 30.0, "su_kpa": 20.0,
             "effective_unit_weight_kn_m3": 6.0, "eps50": 0.02, "j": 0.5},
        ]},
        "load_case": {"head_shear_kn": shear, "head_moment_kn_m": moment, "cyclic": False},
        "numerics": {"nodes": nodes},
    }


def pisa_clay() -> dict:
    """The 8 m monopile (L/D = 4) of test_lateral_pile_pisa_7317.py, all four components."""
    return {
        "geometry": {"diameter_m": 8.0, "embedded_length_m": 32.0, "ei_kn_m2": 3.0e9},
        "soil": {"method": "pisa_cowden_clay_py", "layers": [
            {"top_m": 0.0, "bottom_m": 12.0, "su_kpa": 80.0, "g0_kpa": 5.0e4},
            {"top_m": 12.0, "bottom_m": 32.0, "su_kpa": 120.0, "g0_kpa": 5.0e4},
        ]},
        "load_case": {"head_shear_kn": 50.0, "head_moment_kn_m": 0.0},
        "numerics": {"nodes": 481},
    }


# --- CHANGES 1: the head moment ------------------------------------------------


def test_hetenyi_end_moment_peak_is_m0_at_the_head():
    m0 = 50.0
    result = run_lateral_pile_case(winkler(0.0, m0))
    assert result["max_moment_kn_m"] == pytest.approx(m0, rel=1e-12)
    assert result["max_moment_depth_m"] == 0.0
    profile = result["moment_profile_kn_m"]
    # Positive M0 gives negative y0 and negative EI y'' below the head.
    assert result["head_displacement_m"] < 0.0
    assert profile[0] == -m0
    for i in (1, 10, 31, 80):  # z = 0.025, 0.25, 0.775, 2.0 m
        z = result["depths_m"][i]
        expected = m0 * math.exp(-BETA * z) * (math.cos(BETA * z) + math.sin(BETA * z))
        assert -profile[i] == pytest.approx(expected, rel=2e-3), z


@pytest.mark.parametrize("nodes", [121, 31])
def test_applied_head_moment_is_the_peak_in_the_review_case(nodes):
    """Review evidence: H 100 kN, M0 1000 kN m; main reported 974.6 (121) and 893.5 (31)."""
    result = run_lateral_pile_case(clay(100.0, 1000.0, nodes))
    assert result["max_moment_kn_m"] == 1000.0
    assert result["max_moment_depth_m"] == 0.0
    profile = result["moment_profile_kn_m"]
    assert profile[0] == -1000.0
    assert profile[1] < 0.0  # same sign as the head value: no jump through zero


def test_head_moment_sign_follows_the_load():
    result = run_lateral_pile_case(clay(0.0, -1000.0))
    assert result["moment_profile_kn_m"][0] == 1000.0
    assert result["moment_profile_kn_m"][1] > 0.0
    assert result["max_moment_kn_m"] == 1000.0


def test_zero_head_moment_keeps_a_positive_zero_at_the_head():
    profile = run_lateral_pile_case(clay())["moment_profile_kn_m"]
    assert profile[0] == 0.0 and math.copysign(1.0, profile[0]) == 1.0
    assert profile[-1] == 0.0 and math.copysign(1.0, profile[-1]) == 1.0


def test_pisa_toe_moment_is_the_base_moment_reaction():
    result = run_lateral_pile_case(pisa_clay())
    profile = result["moment_profile_kn_m"]
    assert result["base_moment_kn_m"] != 0.0
    assert profile[-1] == -result["base_moment_kn_m"]
    assert math.copysign(1.0, profile[-1]) == math.copysign(1.0, profile[-2])


# --- CHANGES 2: case ids -------------------------------------------------------


def test_ids_keep_twelve_significant_figures_and_write_every_file(tmp_path):
    cases = expand_case_matrix(clay(), {"geometry.diameter_m": [1.0000001, 1.0000002]})
    assert [c["case_id"] for c in cases] == ["lp-diameter_m=1.0000001", "lp-diameter_m=1.0000002"]
    paths = write_case_specs(cases, tmp_path)
    assert len(set(paths)) == 2
    assert sorted(p.name for p in tmp_path.iterdir()) == sorted(p.name for p in paths)


@pytest.mark.parametrize("values", [[1.0, 1.0], [1.0, 1.0 + 1e-13], [2, 2.0, np.float64(2.0)]])
def test_colliding_axis_values_are_refused(values):
    with pytest.raises(ValueError, match="duplicate case_id"):
        expand_case_matrix(clay(), {"geometry.diameter_m": values})


def test_write_refuses_duplicate_ids_before_writing_anything(tmp_path):
    case = {"case_id": "lp-x", "geometry": {}}
    with pytest.raises(ValueError, match="duplicate case_id"):
        write_case_specs([case, dict(case)], tmp_path / "out")
    with pytest.raises(ValueError, match="duplicate case_id"):
        write_case_specs([case, {"case_id": "LP-X"}], tmp_path / "out")
    assert not (tmp_path / "out").exists()


@pytest.mark.parametrize("case_id", ["../escape", "a/b", "", ".hidden", "-x", None, 3, True])
def test_write_refuses_an_id_that_is_not_a_safe_file_name(tmp_path, case_id):
    with pytest.raises(ValueError, match="case_id"):
        write_case_specs([{"case_id": case_id}], tmp_path)
    assert list(tmp_path.iterdir()) == []


def test_write_without_a_case_id_column_raises_key_error(tmp_path):
    with pytest.raises(KeyError):
        write_case_specs([{"geometry": {}}], tmp_path)


def test_text_axis_value_with_a_slash_is_sanitised(tmp_path):
    cases = expand_case_matrix(clay(), {"soil.method": ["a/b"]})
    assert cases[0]["case_id"] == "lp-method=a_b"
    assert cases[0]["soil"]["method"] == "a/b"
    (path,) = write_case_specs(cases, tmp_path)
    assert path.parent == tmp_path and path.exists()


def test_numpy_axis_values_are_stored_as_plain_numbers(tmp_path):
    cases = expand_case_matrix(clay(), {"numerics.nodes": np.array([61, 121], dtype=np.int64),
                                        "geometry.diameter_m": [np.float64(1.5)]})
    assert [c["numerics"]["nodes"] for c in cases] == [61, 121]
    assert all(type(c["numerics"]["nodes"]) is int for c in cases)
    assert type(cases[0]["geometry"]["diameter_m"]) is float
    paths = write_case_specs(cases, tmp_path)
    assert yaml.safe_load(paths[1].read_text())["numerics"]["nodes"] == 121


BAD_SCALARS = [True, np.bool_(True), np.timedelta64(1, "s"), np.datetime64("2020-01-01"),
               datetime.timedelta(seconds=1), datetime.datetime(2020, 1, 1), 1 + 0j, "1.0",
               "x", None, float("nan"), float("inf"), np.ma.masked]


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_numeric_axis_values_are_refused_at_expansion(bad):
    with pytest.raises((TypeError, ValueError)):
        expand_case_matrix(clay(), {"geometry.diameter_m": [1.0, bad]})


def test_flag_axis_takes_only_booleans():
    cases = expand_case_matrix(clay(), {"load_case.cyclic": [True, np.bool_(False)]})
    assert [c["load_case"]["cyclic"] for c in cases] == [True, False]
    with pytest.raises(TypeError, match="boolean"):
        expand_case_matrix(clay(), {"load_case.cyclic": ["false"]})


@pytest.mark.parametrize("axis", ["1.0", np.ma.array([1.0, 2.0], mask=[0, 1]),
                                  np.array([[1.0, 2.0]]), 1.0, None])
def test_malformed_axes_are_refused(axis):
    with pytest.raises((TypeError, ValueError)):
        expand_case_matrix(clay(), {"geometry.diameter_m": axis})


def test_axis_on_a_missing_column_raises_key_error():
    with pytest.raises(KeyError):
        expand_case_matrix(clay(), {"geometry.wall_m": [0.05]})


# --- Input domain of run_lateral_pile_case --------------------------------------

FIELDS = [
    ("geometry", "diameter_m"), ("geometry", "embedded_length_m"), ("geometry", "ei_kn_m2"),
    ("load_case", "head_shear_kn"), ("load_case", "head_moment_kn_m"),
    ("layer", "top_m"), ("layer", "bottom_m"), ("layer", "su_kpa"),
    ("layer", "effective_unit_weight_kn_m3"), ("layer", "eps50"), ("layer", "j"),
    ("numerics", "nodes"), ("numerics", "relaxation"), ("numerics", "max_iterations"),
    ("numerics", "displacement_tolerance_m"), ("numerics", "force_tolerance_kn"),
    ("numerics", "grid_first_m"), ("numerics", "grid_ratio"), ("numerics", "grid_points"),
]


def _with(block: str, key: str, value) -> dict:
    spec = clay()
    target = spec["soil"]["layers"][0] if block == "layer" else spec[block]
    target[key] = value
    return spec


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
@pytest.mark.parametrize("block, key", FIELDS)
def test_every_numeric_input_refuses_non_real_values(block, key, bad):
    with pytest.raises((TypeError, ValueError), match=key):
        run_lateral_pile_case(_with(block, key, bad))


@pytest.mark.parametrize("bad", ["false", "False", 0, 1, None, np.int64(0)], ids=repr)
def test_cyclic_flag_takes_only_booleans(bad):
    with pytest.raises(TypeError, match="cyclic"):
        run_lateral_pile_case(_with("load_case", "cyclic", bad))


@pytest.mark.parametrize("nodes", [1, 4, 121.5, -121])
def test_nodes_must_be_a_whole_number_of_at_least_five(nodes):
    with pytest.raises(ValueError, match="nodes"):
        run_lateral_pile_case(_with("numerics", "nodes", nodes))


@pytest.mark.parametrize("key, bad", [("relaxation", 0.0), ("relaxation", 1.5),
                                      ("grid_ratio", 1.0), ("grid_points", 0),
                                      ("max_iterations", 0), ("force_tolerance_kn", 0.0)])
def test_numerics_out_of_range_are_refused(key, bad):
    with pytest.raises(ValueError, match=key):
        run_lateral_pile_case(_with("numerics", key, bad))


@pytest.mark.parametrize("bad", [[0.1, float("nan")], [0.1, True], "0.1", [0.1, -0.2]], ids=repr)
def test_pisa_fractions_must_be_non_negative_finite_numbers(bad):
    with pytest.raises(ValueError, match="pisa_normalized_displacements"):
        run_lateral_pile_case(_with("numerics", "pisa_normalized_displacements", bad))


@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_winkler_modulus_refuses_non_real_values(bad):
    spec = winkler(100.0, 0.0, nodes=121)
    spec["soil"]["modulus_kn_m2"] = bad
    with pytest.raises((TypeError, ValueError), match="modulus_kn_m2"):
        run_lateral_pile_case(spec)


@pytest.mark.parametrize("block, key", [("geometry", "diameter_m"), ("load_case", "head_shear_kn"),
                                        ("layer", "su_kpa")])
def test_a_fully_missing_column_raises_key_error(block, key):
    spec = clay()
    target = spec["soil"]["layers"][0] if block == "layer" else spec[block]
    del target[key]
    with pytest.raises(KeyError):
        run_lateral_pile_case(spec)


def test_numpy_integer_and_float_inputs_give_the_plain_result():
    plain = run_lateral_pile_case(clay(100.0, 1000.0))
    spec = clay(np.int64(100), np.float32(1000.0), np.int64(121))
    spec["geometry"]["ei_kn_m2"] = np.float64(2.0e6)
    spec["soil"]["layers"][0]["su_kpa"] = np.int32(20)
    numpy = run_lateral_pile_case(spec)
    assert numpy["head_displacement_m"] == plain["head_displacement_m"]
    assert numpy["max_moment_kn_m"] == plain["max_moment_kn_m"] == 1000.0
    assert type(numpy["numerics"]["nodes"]) is int


def test_the_caller_spec_is_not_modified():
    spec = clay(100.0, 1000.0)
    before = copy.deepcopy(spec)
    run_lateral_pile_case(spec)
    assert spec == before


def test_combined_winkler_load_without_diameter():
    # Hetenyi (1946), section 9: superpose the head force and end couple.
    spec = winkler(100.0, 50.0)
    del spec["geometry"]["diameter_m"]
    result = run_lateral_pile_case(spec)
    expected = 2 * BETA * (100.0 - BETA * 50.0) / K
    assert result["head_displacement_m"] == pytest.approx(expected, rel=0.002)
    assert result["moment_profile_kn_m"][0] == -50.0


def test_reexpanding_case_updates_generated_metadata():
    key = "load_case.head_shear_kn"
    base, = expand_case_matrix(clay(), {key: [100]})
    case, = expand_case_matrix(base, {key: [200]})
    assert case["case_id"] == "lp-head_shear_kn=200"
    assert case["matrix"] == {key: case["load_case"]["head_shear_kn"]} == {key: 200.0}
    assert base["case_id"] == "lp-head_shear_kn=100"


@pytest.mark.parametrize("index", ["-1", "00", "+0"])
def test_axis_alias_cannot_overwrite_another_strength(index):
    with pytest.raises(ValueError, match="index"):
        expand_case_matrix(clay(), {"soil.layers.0.su_kpa": [10, 20],
                                    f"soil.layers.{index}.su_kpa": [40]})


@pytest.mark.parametrize("reverse", [False, True])
def test_parent_and_child_axes_cannot_overwrite_each_other(reverse):
    axes = [("load_case", [clay()["load_case"]]), ("load_case.head_shear_kn", [50, 100])]
    with pytest.raises(ValueError, match="overlap"):
        expand_case_matrix(clay(), dict(reversed(axes) if reverse else axes))


def test_signed_zero_load_is_one_case():
    with pytest.raises(ValueError, match="duplicate case_id"):
        expand_case_matrix(clay(), {"load_case.head_shear_kn": [0.0, -0.0]})


@pytest.mark.parametrize("name", ["lp-x", "LP-X"])
def test_existing_file_blocks_the_whole_batch(tmp_path, name):
    path, = write_case_specs([{"case_id": "lp-x", "original": True}], tmp_path)
    before = path.read_bytes()
    with pytest.raises(FileExistsError):
        write_case_specs([{"case_id": "lp-y"}, {"case_id": name}], tmp_path)
    assert list(tmp_path.iterdir()) == [path]
    assert path.read_bytes() == before


def test_layer_label_is_text_and_case_id_is_checked():
    spec = clay()
    spec["soil"]["layers"][0]["label"] = "upper clay"
    assert run_lateral_pile_case(spec)["method"] == "matlock_1970_soft_clay"
    spec["case_id"] = True
    with pytest.raises(TypeError, match="case_id"):
        run_lateral_pile_case(spec)
