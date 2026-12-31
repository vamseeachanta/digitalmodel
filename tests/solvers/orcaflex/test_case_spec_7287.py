"""Solver-neutral case spec, full-factorial and Latin hypercube expanders (#7287, slice 1).

Kept with the OrcaFlex tests: the next slice bridges these specs to modular_generator.
"""
import copy

import pytest
import yaml

from digitalmodel.parametrics.case_spec import (
    CASE_SPEC_SCHEMA,
    CaseSpecError,
    dump_yaml,
    full_factorial,
    latin_hypercube,
    validate_case_spec,
)

RISER = {
    "case_id": "scr-base",
    "basis": {"status": "synthetic", "statement": "generic example, not a project"},
    "structure": {"type": "steel_catenary_riser", "water_depth_m": 1000.0},
    "line_types": [{"name": "riser-pipe", "outer_diameter_m": 0.3239, "wall_thickness_m": 0.0254}],
    "environment": {"water_depth_m": 1000.0, "wave": {"hs_m": 2.0, "tp_s": 8.0, "heading_deg": 0.0},
                    "current": {"surface_speed_m_s": 0.5}},
    "soil": {"type": "clay", "status": "synthetic"},
    "load_case": {"name": "operating", "type": "dynamic"},
    "analysis": {"solver": "neutral", "duration_s": 10800.0},
}
MOORING = {**copy.deepcopy(RISER), "case_id": "mooring-base",
           "structure": {"type": "spread_mooring", "lines": 12},
           "line_types": [{"name": "chain", "nominal_diameter_m": 0.12}]}


def test_examples_validate_and_schema_lists_sections():
    for spec in (RISER, MOORING):
        validate_case_spec(spec)
    assert set(CASE_SPEC_SCHEMA["required"]) == {
        "case_id", "basis", "structure", "line_types", "environment", "soil",
        "load_case", "analysis"}


@pytest.mark.parametrize("key", ["structure", "line_types", "environment", "soil",
                                 "load_case", "analysis", "basis", "case_id"])
def test_missing_section_is_refused(key):
    spec = copy.deepcopy(RISER)
    del spec[key]
    with pytest.raises(CaseSpecError):
        validate_case_spec(spec)


def test_full_factorial_worked_matrix():
    axes = {"environment.water_depth_m": [500.0, 1000.0, 1500.0],
            "environment.wave.hs_m": [2.0, 5.0, 9.0],
            "line_types.0.outer_diameter_m": [0.2731, 0.3239]}
    cases = full_factorial(RISER, axes)
    assert len(cases) == 3 * 3 * 2 == 18
    assert len({c["case_id"] for c in cases}) == 18
    assert {(c["environment"]["water_depth_m"], c["environment"]["wave"]["hs_m"],
             c["line_types"][0]["outer_diameter_m"]) for c in cases} == {
        (d, h, o) for d in (500.0, 1000.0, 1500.0) for h in (2.0, 5.0, 9.0) for o in (0.2731, 0.3239)}
    for case in cases:
        validate_case_spec(case)
        assert case["parameters"]["environment.wave.hs_m"] == case["environment"]["wave"]["hs_m"]
        assert case["case_id"].startswith("scr-base-")
    assert RISER["environment"]["wave"]["hs_m"] == 2.0  # base unchanged
    assert full_factorial(RISER, axes) == cases  # deterministic


def test_mooring_matrix_and_yaml_round_trip(tmp_path):
    cases = full_factorial(MOORING, {"environment.wave.heading_deg": [0.0, 45.0, 90.0, 135.0],
                                     "load_case.name": ["intact", "one-line-damaged"]})
    assert len(cases) == 8
    path = dump_yaml(cases, tmp_path / "cases.yml")
    assert yaml.safe_load(path.read_text(encoding="utf-8")) == cases


def test_unknown_path_and_empty_axis_are_refused():
    with pytest.raises(CaseSpecError, match="path"):
        full_factorial(RISER, {"environment.wind.speed_m_s": [10.0]})
    with pytest.raises(CaseSpecError):
        full_factorial(RISER, {"environment.wave.hs_m": []})
    with pytest.raises(CaseSpecError):
        full_factorial(RISER, {"case_id": ["x"]})


def test_latin_hypercube_is_stratified_and_seeded():
    ranges = {"environment.wave.hs_m": (1.0, 9.0), "environment.wave.tp_s": (6.0, 16.0)}
    cases = latin_hypercube(RISER, ranges, n_samples=10, seed=7)
    assert len(cases) == 10
    for path, (low, high) in ranges.items():
        strata = sorted(int((c["parameters"][path] - low) / (high - low) * 10) for c in cases)
        assert strata == list(range(10))
    assert latin_hypercube(RISER, ranges, n_samples=10, seed=7) == cases
    assert latin_hypercube(RISER, ranges, n_samples=10, seed=8) != cases
    for case in cases:
        validate_case_spec(case)
        assert case["parameters"]["seed"] == 7


@pytest.mark.parametrize("ranges", [{"environment.wave.hs_m": (5.0, 1.0)},
                                    {"environment.wave.hs_m": (1.0, float("nan"))}])
def test_latin_hypercube_rejects_bad_ranges(ranges):
    with pytest.raises(CaseSpecError):
        latin_hypercube(RISER, ranges, n_samples=4, seed=1)


@pytest.mark.parametrize("reverse", [False, True])
def test_overlapping_axes(reverse):
    base = {**RISER, "structure": {"position": [760, 0, 0]}}
    axes = {"structure.position": [[760, 0, 0]], "structure.position.0": [740, 780]}
    with pytest.raises(CaseSpecError, match="overlap"):
        full_factorial(base, dict(reversed(axes.items())) if reverse else axes)


def test_aliases_are_independent():
    base = {**RISER, "line_types": yaml.safe_load("[&line {d: 1}, *line]")}
    cases = full_factorial(base, {"line_types.0.d": [.3, .4], "line_types.1.d": [.2]})
    assert [[line["d"] for line in c["line_types"]] for c in cases] == [[.3, .2], [.4, .2]]


def test_masked_correlation():
    import numpy as np
    from digitalmodel.parametrics.case_spec import correlated_latin_hypercube

    matrix = np.ma.array([[1, .9], [.9, 1]], mask=[[0, 1], [1, 0]])
    with pytest.raises(CaseSpecError, match="correlation"):
        correlated_latin_hypercube(RISER, {"environment.wave.hs_m": (1, 9),
                                          "environment.wave.tp_s": (6, 16)},
                                   correlation=matrix, n_samples=200, seed=11)


def test_list_of_masked_correlation_rows():
    # #8944 review round 2, point 3: list() of a masked matrix gives masked
    # rows, whose plain cast would read the hidden 0.9.
    import numpy as np
    from digitalmodel.parametrics.case_spec import correlated_latin_hypercube

    rows = list(np.ma.array([[1, .9], [.9, 1]], mask=[[0, 1], [1, 0]]))
    with pytest.raises(CaseSpecError, match="correlation"):
        correlated_latin_hypercube(RISER, {"environment.wave.hs_m": (1, 9),
                                          "environment.wave.tp_s": (6, 16)},
                                   correlation=rows, n_samples=200, seed=11)


def _wave_table(*heights):
    return {"paths": ["environment.wave.hs_m"],
            "cells": [{"values": [h], "weight": 1} for h in heights]}


@pytest.mark.parametrize("bad", [None, True, float("nan"), "3"])
def test_joint_heights(bad):
    from digitalmodel.parametrics.case_spec import joint_table_cases, joint_table_sample

    with pytest.raises(CaseSpecError):
        joint_table_cases(RISER, _wave_table(bad))
    with pytest.raises(CaseSpecError):
        joint_table_sample(RISER, _wave_table(bad), n_samples=3, seed=1)


def test_joint_numpy_height():
    import numpy as np
    from digitalmodel.parametrics.case_spec import joint_table_cases

    case, = joint_table_cases(RISER, _wave_table(np.int64(4)))
    assert type(case["environment"]["wave"]["hs_m"]) is int


def test_same_physical_state_is_duplicate():
    from digitalmodel.parametrics.case_spec import joint_table_cases

    with pytest.raises(CaseSpecError, match="repeats"):
        joint_table_cases(RISER, _wave_table(1, 1.0, 3))
    with pytest.raises(CaseSpecError, match="duplicate"):
        full_factorial(RISER, {"environment.wave.hs_m": [1, 1.0, 3]})


@pytest.mark.parametrize("bounds", [None, [1], [1, 2, 3]])
def test_two_bounds_required(bounds):
    with pytest.raises(CaseSpecError, match="hs_m"):
        latin_hypercube(RISER, {"environment.wave.hs_m": bounds}, n_samples=3, seed=0)
