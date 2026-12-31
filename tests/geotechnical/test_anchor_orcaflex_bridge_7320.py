"""Neutral anchor case to a modular-generator mooring anchor endpoint (#7320).

The holding capacity is not an OrcaFlex input: OrcaFlex holds a mooring anchor
as a fixed end. The bridge therefore emits the endpoint for the generator and
keeps the capacity as a check on the anchor tension from the run.

Spot value: NAVFAC SP-2209-OCN Section 7.5.2, Equation 7-2, Table 7.5-1:
Stevpris Mk3 in soft clay, 10 kips in air, 22.7 * 10**0.92 = 188.81 kips
= 839.9 kN (already pinned in tests/geotechnical/test_anchor_cases.py).
"""

import pytest

from digitalmodel.geotechnical.anchor_cases import (
    AnchorCaseError,
    anchor_case_matrix,
    anchor_tension_check,
    mooring_anchor_endpoint,
)
from digitalmodel.geotechnical.anchors import KN_PER_KIP
from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import MooringEndpoint

CAPACITY_KN = 22.7 * 10**0.92 * KN_PER_KIP  # 839.9 kN


def case(anchor="stevpris_mk3", weight_kn=10 * KN_PER_KIP, soil="soft_clay"):
    return anchor_case_matrix((anchor,), (weight_kn,), (soil,))[0]


def test_endpoint_validates_against_the_generator_schema():
    endpoint = mooring_anchor_endpoint(case(), position_m=[-800.0, 0.0, -1000.0])
    assert endpoint == {"type": "anchor", "position": [-800.0, 0.0, -1000.0], "vessel": None}
    assert MooringEndpoint(**endpoint).position == [-800.0, 0.0, -1000.0]


@pytest.mark.parametrize("position", [[0.0, 0.0], [0.0, 0.0, float("nan")],
                                      [0.0, True, -100.0], "0,0,-100"])
def test_endpoint_rejects_unusable_positions(position):
    with pytest.raises(AnchorCaseError, match="position_m"):
        mooring_anchor_endpoint(case(), position_m=position)


def test_endpoint_rejects_a_case_that_is_not_a_drag_anchor_case():
    bad = {**case(), "geometry": {"anchor_class": "suction_caisson"}}
    with pytest.raises(AnchorCaseError):
        mooring_anchor_endpoint(bad, position_m=[0.0, 0.0, -100.0])


def test_tension_check_against_the_handbook_capacity():
    check = anchor_tension_check(case(), anchor_tension_kn=420.0)
    assert check["holding_capacity_kn"] == pytest.approx(839.9, abs=0.1)
    assert check["utilisation"] == pytest.approx(420.0 / CAPACITY_KN, rel=1e-9)
    assert check["status"] == "computed"
    assert check["factor_of_safety"] == "none applied"
    assert check["locator"] == "Section 7.5.2, Equation 7-2, Table 7.5-1"
    assert check["condition"] == "parallel to the seafloor (handbook condition)"


def test_tension_check_keeps_extrapolation_visible():
    check = anchor_tension_check(case(weight_kn=150 * KN_PER_KIP), anchor_tension_kn=100.0)
    assert check["status"] == "extrapolated"


def test_tension_check_refuses_a_capacity_that_is_not_established():
    check = anchor_tension_check(case(anchor="stevpris_mk5", soil="sand"), anchor_tension_kn=100.0)
    assert check["holding_capacity_kn"] == "not established"
    assert check["utilisation"] == "not established"
    assert check["status"] == "no published value"


def test_uplift_at_the_anchor_leaves_the_handbook_condition():
    check = anchor_tension_check(case(), anchor_tension_kn=420.0, uplift_angle_deg=5.0)
    assert check["utilisation"] == "not established"
    assert check["status"] == "outside handbook condition"
    assert "uplift" in check["notes"][-1]


@pytest.mark.parametrize("kwargs", [
    {"anchor_tension_kn": -1.0},
    {"anchor_tension_kn": float("inf")},
    {"anchor_tension_kn": True},
    {"anchor_tension_kn": 1.0, "uplift_angle_deg": -2.0},
    {"anchor_tension_kn": 1.0, "uplift_angle_deg": 95.0},
])
def test_tension_check_rejects_unusable_inputs(kwargs):
    with pytest.raises(AnchorCaseError):
        anchor_tension_check(case(), **kwargs)
