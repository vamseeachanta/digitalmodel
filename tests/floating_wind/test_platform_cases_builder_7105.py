"""F44 (#7105 module report): ``to_modular_spec`` refuses a builder it does not know.

Before the fix, a hand-edited case whose ``method.builder`` was anything other than
"iea15" was sent to the OC4 builder: "orcaflex" on an OC4 case built an OC4 model
without a word, and "IEA15" on the IEA case failed with a bare ``KeyError: 'hull_length'``.
"""

from __future__ import annotations

import copy

import pytest

from digitalmodel.floating_wind.platform_cases import (
    DEFAULT_SEA_STATES,
    ROOT,
    expand_cases,
    load_platforms,
    to_modular_spec,
)


@pytest.fixture(scope="module")
def cases():
    rows = load_platforms(ROOT / "data" / "floating_wind_platforms")
    built = expand_cases(rows, sea_states=DEFAULT_SEA_STATES, headings_deg=[0.0])
    return {c["method"]["builder"]: c for c in built if c["method"]["builder"] is not None}


@pytest.mark.parametrize(
    ("builder_of_case", "bad"),
    [("oc4", "orcaflex"), ("oc4", "OC4"), ("iea15", "IEA15"), ("iea15", "iea15 "), ("iea15", 15),
     ("iea15", True)],
)
def test_unknown_builder_is_refused(cases, builder_of_case, bad):
    case = copy.deepcopy(cases[builder_of_case])
    case["method"]["builder"] = bad
    with pytest.raises(ValueError, match=r"builder must be one of \[.iea15., .oc4.\] or None"):
        to_modular_spec(case)


@pytest.mark.parametrize("builder", ["iea15", "oc4"])
def test_known_builders_still_build(cases, builder):
    spec = to_modular_spec(cases[builder])
    assert spec["metadata"]["name"] == cases[builder]["case_id"]


def test_operating_thrust_cannot_ignore_heading(cases):
    case = copy.deepcopy(cases["oc4"])
    case["load_case"]["type"] = "operating"
    case["environment"]["wind"].update(speed_m_s=12, heading_deg=90)
    case["environment"]["waves"]["heading_deg"] = 90
    from digitalmodel.solvers.orcaflex.modular_generator.routers.fowt_router import FowtRouter
    from digitalmodel.solvers.orcaflex.modular_generator.schema.fowt import FowtSpec

    model = to_modular_spec(case)["fowt"]
    model["rotor_thrust"].update(thrust=800, shaft_tilt=5, hub_position=[-5, 0, 90])
    hub = FowtRouter().route(FowtSpec(**model))["buoys_6d"][0]["properties"]
    assert hub["InitialPosition"] == pytest.approx([0, -5, 90])
    assert hub["LocalAppliedLoads"][0]["Force"] == pytest.approx(
        [0, 796.956, -69.725], abs=0.001)
