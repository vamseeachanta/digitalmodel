# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Catalogue mass carried into the OrcaFlex line types of the mooring bridge (#7303).

Expected masses are the catalogue values the bridge reads, not router defaults:
- chain R4 studless 76 mm: 0.0199 x 76^2 = 114.9424 kg/m (data/mooring_chain,
  Orcina OrcaFlex help "Chain", studless); the router default is 0.0219 d^2;
- wire and polyester: the MoorPy seed rows (``rope_properties``), each
  ``mass_in_air_kg_per_m``.
Polyester keeps the router's free-flooding displacement diameter,
sqrt(4 m / (pi rho_f)) with rho_f = 1.38 te/m^3, now from the catalogue mass.
"""

import math

import pytest

from digitalmodel.data_systems import mooring_rope_cases as rope
from digitalmodel.solvers.orcaflex.modular_generator.routers.mooring_router import (
    POLYESTER_DEFAULTS,
    MooringRouter,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import MooringSegment

LAYOUT = {"n_legs": 3, "first_azimuth_deg": 0.0, "anchor_radius_m": 1200.0,
          "fairlead_radius_m": 40.0, "fairlead_z_m": -10.0}


def _line_types(segments):
    spec = rope.to_orcaflex(rope.composite_spread_case(segments, water_depth_m=300.0, **LAYOUT))
    routed = MooringRouter().route(spec.mooring)
    return {lt["name"]: lt for lt in routed["line_types"]}


def _by_prefix(line_types, prefix):
    (match,) = [lt for name, lt in line_types.items() if name.startswith(prefix)]
    return match["properties"]


def test_chain_line_type_uses_the_catalogue_studless_mass():
    leg = [rope.chain_segment("R4", 76.0, "studless", length_m=150.0),
           rope.rope_segment("polyester", 76.0, length_m=1200.0),
           rope.chain_segment("R4", 76.0, "studless", length_m=100.0)]
    chain = _by_prefix(_line_types(leg), "chain_76mm_R4")
    assert chain["MassPerUnitLength"] == pytest.approx(114.9424e-3)
    assert leg[0]["mass_note"]["status"].startswith("OrcaFlex model uses the catalogue mass")


@pytest.mark.parametrize("material, diameter", [("wire", 32.0), ("polyester", 76.0)])
def test_rope_line_type_uses_the_catalogue_mass(material, diameter):
    seg = rope.rope_segment(material, diameter, length_m=1400.0)
    catalogue_te_m = seg["properties"]["mass_in_air_kg_per_m"] / 1000.0
    props = _by_prefix(_line_types([seg]), "wire" if material == "wire" else "polyester")
    assert props["MassPerUnitLength"] == pytest.approx(catalogue_te_m)
    if material == "polyester":
        od = math.sqrt(4 * catalogue_te_m / POLYESTER_DEFAULTS["fibre_density_te_m3"] / math.pi)
        assert props["OD"] == pytest.approx(od)


def test_chain_mass_override_needs_its_basis():
    with pytest.raises(ValueError, match="property_basis"):
        MooringSegment(type="chain", diameter=0.076, length=100.0, grade="R4",
                       mass_per_length=0.115)


def test_drag_override_is_still_refused_for_chain():
    with pytest.raises(ValueError, match="hmpe and nylon"):
        MooringSegment(type="chain", diameter=0.076, length=100.0, grade="R4",
                       drag_coefficient=2.4)


def test_mass_override_names_a_distinct_line_type_and_default_is_unchanged():
    router = MooringRouter()
    default = MooringSegment(type="chain", diameter=0.076, length=100.0, grade="R4")
    cited = MooringSegment(type="chain", diameter=0.076, length=100.0, grade="R4",
                           mass_per_length=0.1149424, property_basis="catalogue row")
    lt_default = router._segment_to_linetype(default)
    lt_cited = router._segment_to_linetype(cited)
    assert lt_default["name"] == "chain_76mm_R4"
    assert lt_default["properties"]["MassPerUnitLength"] == pytest.approx(0.0219e-3 * 76**2)
    assert lt_cited["name"] != lt_default["name"]
    assert lt_cited["properties"]["MassPerUnitLength"] == pytest.approx(0.1149424)
