"""Hand checks of PipeProperties system totals (issue #5047).

Two-pipe system, SI units per metre: a 0.3239 m x 0.0159 m steel pipe with
800 kg/m3 contents inside a 0.508 m x 0.0127 m steel casing whose annulus is
flooded with 1025 kg/m3 seawater. Steel density 7850 kg/m3. No coatings and no
corrosion allowance. The expected values are written out below from the
annulus geometry, not from the module.
"""

import math

import pytest

from digitalmodel.infrastructure.base_solvers.marine.pipe_properties import (
    PipeProperties,
)

STEEL = 7850.0
SEAWATER = 1025.0
CONTENTS = 800.0


def _pipe_cfg(od, wt, internal_density, external_density, coatings=None):
    return {
        "Nominal_OD": od,
        "Nominal_ID": None,
        "Design_WT": wt,
        "Corrosion_Allowance": 0.0,
        "average_internal_metal_loss_percentage": 0,
        "Material": {"name": "steel", "grade": "API 5L X65", "Rho": STEEL},
        "coatings": [] if coatings is None else coatings,
        "internal_fluid": {
            "density": internal_density,
            "pressure": {
                "pressure": 0.0,
                "top_side_elevation": 0.0,
                "reference_water_depth": 0.0,
            },
        },
        "external_fluid": {"density": external_density},
    }


def _area(d):
    return math.pi / 4 * d**2


# Inner pipe: OD 0.3239 m, ID 0.3239 - 2 x 0.0159 = 0.2921 m
AO_INNER = _area(0.3239)
AI_INNER = _area(0.2921)
# Casing: OD 0.508 m, ID 0.508 - 2 x 0.0127 = 0.4826 m
AO_CASING = _area(0.508)
AI_CASING = _area(0.4826)

STEEL_INNER = STEEL * (AO_INNER - AI_INNER)  # 120.772 kg/m
STEEL_CASING = STEEL * (AO_CASING - AI_CASING)  # 155.128 kg/m


@pytest.fixture(scope="module")
def system():
    pp = PipeProperties()
    # The inner pipe is immersed in the annulus fluid (seawater); the casing
    # carries the annulus fluid as its internal fluid and sits in seawater.
    pipes = [
        pp.pipe_properties(_pipe_cfg(0.3239, 0.0159, CONTENTS, SEAWATER)),
        pp.pipe_properties(_pipe_cfg(0.508, 0.0127, SEAWATER, SEAWATER)),
    ]
    return pipes, pp.get_system_properties(pipes)


def test_steel_areas_match_hand_values(system):
    pipes, totals = system
    assert pipes[0]["section"]["A"] == pytest.approx(0.0153850, rel=1e-5)
    assert pipes[1]["section"]["A"] == pytest.approx(0.0197616, rel=1e-5)
    assert totals["A"] == pytest.approx(
        (AO_INNER - AI_INNER) + (AO_CASING - AI_CASING), rel=1e-12
    )


def test_mass_in_air_totals(system):
    _, totals = system
    air = totals["mass"]["air"]
    assert air["without_internal_fluid"] == pytest.approx(
        STEEL_INNER + STEEL_CASING, rel=1e-12
    )
    assert air["without_internal_fluid"] == pytest.approx(275.901, abs=1e-3)
    # Contents fill the inner bore; seawater fills the whole casing bore,
    # counted per pipe (the inner pipe's displacement is removed below).
    assert air["with_internal_fluid"] == pytest.approx(
        STEEL_INNER + STEEL_CASING + CONTENTS * AI_INNER + SEAWATER * AI_CASING,
        rel=1e-12,
    )
    assert air["with_internal_fluid"] == pytest.approx(517.005, abs=1e-3)


def test_mass_in_water_totals(system):
    _, totals = system
    water = totals["mass"]["water"]
    displaced = SEAWATER * (AO_INNER + AO_CASING)
    assert water["without_internal_fluid"] == pytest.approx(
        STEEL_INNER + STEEL_CASING - displaced, rel=1e-12
    )
    assert water["without_internal_fluid"] == pytest.approx(-16.306, abs=1e-3)
    assert water["with_internal_fluid"] == pytest.approx(224.798, abs=1e-3)


def test_with_fluid_total_equals_pipe_in_pipe_submerged_weight(system):
    """Per-pipe summation equals the physical pipe-in-pipe submerged weight.

    Physical: both steels, contents in the inner bore, seawater in the
    annulus only, less seawater displaced by the casing outer diameter.
    """
    _, totals = system
    pipe_in_pipe = (
        STEEL_INNER
        + STEEL_CASING
        + CONTENTS * AI_INNER
        + SEAWATER * (AI_CASING - AO_INNER)
        - SEAWATER * AO_CASING
    )
    assert totals["mass"]["water"]["with_internal_fluid"] == pytest.approx(
        pipe_in_pipe, rel=1e-12
    )


def test_stiffness_totals_are_sums_of_pipes(system):
    pipes, totals = system
    for key in ("EI", "EA", "GJ"):
        assert totals[key] == pytest.approx(
            sum(p["equivalent"][key] for p in pipes), rel=1e-12
        )
    assert totals["E"] == pipes[0]["equivalent"]["E"]


def test_uncoated_pipe_buoyancy_uses_steel_outer_diameter():
    """An empty coating list previously raised IndexError."""
    pipe = PipeProperties().pipe_properties(
        _pipe_cfg(0.3239, 0.0159, CONTENTS, SEAWATER)
    )
    assert pipe["buoyancy"]["mass"] == pytest.approx(SEAWATER * AO_INNER, rel=1e-12)


def test_coated_pipe_buoyancy_uses_coating_outer_diameter():
    coatings = [{"material": "polypropylene", "thickness": 0.003, "density": 900.0}]
    pipe = PipeProperties().pipe_properties(
        _pipe_cfg(0.3239, 0.0159, CONTENTS, SEAWATER, coatings)
    )
    assert pipe["buoyancy"]["mass"] == pytest.approx(
        SEAWATER * _area(0.3239 + 2 * 0.003), rel=1e-12
    )
