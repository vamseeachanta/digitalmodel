"""HMPE and nylon mooring segments with caller-supplied data (#3977).

The values below are illustrative test inputs, not design data. Hand
calculation of the displacement diameter for a free-flooding fibre rope:
OD = sqrt(4 m / (pi rho_f)). HMPE: m = 0.0060 te/m, rho_f = 0.975 te/m3
gives OD = sqrt(0.024 / (pi * 0.975)) = 0.088518 m.
"""

from __future__ import annotations

import math

import pytest
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.modular_generator.routers.mooring_router import MooringRouter
from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import (
    MooringEndpoint,
    MooringLine,
    MooringSegment,
    MooringSegmentType,
    MooringSystem,
)

DATA = dict(breaking_load=9000.0, axial_stiffness=450000.0, mass_per_length=0.0060,
            fibre_density=0.975, drag_coefficient=1.1, added_mass_coefficient=0.9,
            seabed_lateral_friction=0.4, property_basis="illustrative test input, not design data")


def fibre(kind: MooringSegmentType = MooringSegmentType.HMPE, **changes) -> MooringSegment:
    return MooringSegment(type=kind, diameter=0.1, length=500.0, **{**DATA, **changes})


def test_hmpe_line_type_uses_only_caller_data():
    lt = MooringRouter()._segment_to_linetype(fibre())
    p = lt["properties"]
    assert lt["name"] == "hmpe_100mm_ea450000.0_mu0.4"
    assert p["OD"] == pytest.approx(math.sqrt(4 * 0.0060 / (math.pi * 0.975)))
    assert p["OD"] == pytest.approx(0.088518, abs=1e-6)
    assert (p["MassPerUnitLength"], p["EA"], p["AllowableTension"]) == (0.0060, 450000.0, 9000.0)
    assert p["Cd"][0] == 1.1 and p["Ca"][0] == 0.9
    assert p["SeabedLateralFrictionCoefficient"] == 0.4
    assert p["NormalDragLiftDiameter"] == 0.1
    assert lt["routed_mass_and_od"] == [0.0060, p["OD"]]


def test_nylon_routes_in_a_mixed_line():
    seg = fibre(MooringSegmentType.NYLON, fibre_density=1.14)
    line = MooringLine(name="L1", segments=[seg],
                       anchor=MooringEndpoint(type="anchor", position=[-800.0, 0.0, -300.0]),
                       fairlead=MooringEndpoint(type="fairlead", position=[40.0, 0.0, -10.0],
                                                vessel="FPSO"))
    routed = MooringRouter().route(MooringSystem(lines=[line]))
    assert [lt["name"] for lt in routed["line_types"]] == ["nylon_100mm_ea450000.0_mu0.4"]


@pytest.mark.parametrize("field", ["breaking_load", "axial_stiffness", "mass_per_length",
                                   "fibre_density", "drag_coefficient", "added_mass_coefficient",
                                   "seabed_lateral_friction", "property_basis"])
def test_every_hmpe_property_is_required(field):
    with pytest.raises(ValidationError, match=field):
        fibre(**{field: None})


def test_blank_basis_is_refused():
    with pytest.raises(ValidationError, match="property_basis"):
        fibre(property_basis="  ")


def test_explicit_fields_are_refused_on_defaulted_types():
    with pytest.raises(ValidationError, match="mass_per_length"):
        MooringSegment(type=MooringSegmentType.POLYESTER, diameter=0.12, length=100.0,
                       breaking_load=8000.0, mass_per_length=0.008)
