"""Catalogue friction inside expand_cases (#7297).

The friction coefficients are DNV-RP-F109 (October 2010), Sec. 3.4.6, page 14,
for a concrete-coated pipe: 0.6 on sand, 0.2 on clay, 0.6 on rock, as held in
data/f109_soil_friction. The case soil ``sand_rock`` of Tables 3-5 to 3-8 takes
the sand and rock rows, which are equal.
"""

import pytest

from digitalmodel.subsea.on_bottom_stability.stability_cases import evaluate_case, expand_cases

PIPES = [{"name": "p324", "od_m": 0.3239, "wt_m": 0.0127}]
DENSITIES = {"steel_density_kgm3": 7850.0, "coating_density_kgm3": 3040.0,
             "content_density_kgm3": 0.0, "water_density_kgm3": 1025.0}
LOADS = [{"name": "l1", "peak_horizontal_n_per_m": 500.0, "peak_lift_n_per_m": 200.0}]
SOURCE = "DNV-RP-F109 (2010) Sec. 3.4.6, page 14, concrete-coated pipe"


def _cases(**kwargs):
    args = dict(pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock", "clay"],
                peak_load_sets=LOADS, table="3-6", **DENSITIES)
    args.update(kwargs)
    return expand_cases(**args)


def test_concrete_coating_takes_the_catalogue_friction_and_source():
    cases = _cases(pipe_coating="concrete")
    soil = {c["soil"]["type"]: c["soil"] for c in cases}
    assert soil["sand_rock"]["friction_coefficient"] == 0.6
    assert soil["clay"]["friction_coefficient"] == 0.2
    assert soil["sand_rock"]["friction_basis"] == f"{SOURCE}, sand and rock"
    assert soil["clay"]["friction_basis"] == f"{SOURCE}, clay"


def test_catalogue_friction_is_not_reported_as_a_gap():
    for case in _cases(pipe_coating="concrete"):
        gaps = evaluate_case(case)["gaps"]
        assert not any("friction" in gap for gap in gaps)


def test_caller_friction_stays_a_gap():
    cases = _cases(friction_coefficients={"sand_rock": 0.6, "clay": 0.4})
    for case in cases:
        assert case["soil"]["friction_basis"].startswith("not established")
        assert case["soil"]["friction_basis"] in evaluate_case(case)["gaps"]


def test_both_friction_sources_are_refused():
    with pytest.raises(ValueError, match="not both"):
        _cases(pipe_coating="concrete", friction_coefficients={"sand_rock": 0.6, "clay": 0.4})


def test_neither_friction_source_is_refused():
    with pytest.raises(ValueError, match="friction_coefficients or pipe_coating"):
        _cases()


def test_an_uncoated_thickness_cannot_take_the_concrete_value():
    with pytest.raises(ValueError, match="coating thickness 0"):
        _cases(pipe_coating="concrete", coating_thicknesses_m=[0.0, 0.04])


def test_an_unlisted_coating_is_not_established():
    with pytest.raises(ValueError, match="not established"):
        _cases(pipe_coating="polypropylene")
